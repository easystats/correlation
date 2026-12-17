# Correlation Types

------------------------------------------------------------------------

This vignette can be cited as:

\
[`citation`](https://rdrr.io/r/utils/citation.html)`(``"correlation"``)`

    > To cite package 'correlation' in publications use:
    > 
    >   Makowski, D., Wiernik, B. M., Patil, I., Lüdecke, D., & Ben-Shachar,
    >   M. S. (2022). correlation: Methods for correlation analysis (0.8.3)
    >   [R package]. https://CRAN.R-project.org/package=correlation (Original
    >   work published 2020)
    > 
    >   Makowski, D., Ben-Shachar, M. S., Patil, I., & Lüdecke, D. (2019).
    >   Methods and algorithms for correlation analysis in R. Journal of Open
    >   Source Software, 5(51), 2306. https://doi.org/10.21105/joss.02306
    > 
    > To see these entries in BibTeX format, use 'print(<citation>,
    > bibtex=TRUE)', 'toBibtex(.)', or set
    > 'options(citation.bibtex.max=999)'.

------------------------------------------------------------------------

### Different Methods for Correlations

Correlations tests are arguably one of the most commonly used
statistical procedures, and are used as a basis in many applications
such as exploratory data analysis, structural modeling, data
engineering, etc. In this context, we present **correlation**, a toolbox
for the R language (R Core Team 2019) and part of the
[**easystats**](https://github.com/easystats/easystats) collection,
focused on correlation analysis. Its goal is to be lightweight, easy to
use, and allows for the computation of many different kinds of
correlations, such as:

- **Pearson’s correlation**: This is the most common correlation method.
  It corresponds to the covariance of the two variables normalized
  (i.e., divided) by the product of their standard deviations.

r\_{xy} = \frac{cov(x,y)}{SD_x \times SD_y}

- **Spearman’s rank correlation**: A non-parametric measure of
  correlation, the Spearman correlation between two variables is equal
  to the Pearson correlation between the rank scores of those two
  variables; while Pearson’s correlation assesses linear relationships,
  Spearman’s correlation assesses monotonic relationships (whether
  linear or not). Confidence Intervals (CI) for Spearman’s correlations
  are computed using the Fieller et al. (1957) correction (see Bishara
  and Hittner 2017).

r\_{s\_{xy}} = \frac{cov(rank_x, rank_y)}{SD(rank_x) \times SD(rank_y)}

- **Kendall’s rank correlation**: In the normal case, the Kendall
  correlation is preferred to the Spearman correlation because of a
  smaller gross error sensitivity (GES) and a smaller asymptotic
  variance (AV), making it more robust and more efficient. However, the
  interpretation of Kendall’s tau is less direct compared to that of the
  Spearman’s rho, in the sense that it quantifies the difference between
  the % of concordant and discordant pairs among all possible pairwise
  events. Confidence Intervals (CI) for Kendall’s correlations are
  computed using the Fieller et al. (1957) correction (see Bishara and
  Hittner 2017). For each pair of observations (i ,j) of two variables
  (x, y), it is defined as follows:

\tau\_{xy} = \frac{2}{n(n-1)}\sum\_{i\<j}^{}sign(x_i - x_j) \times
sign(y_i - y_j)

- **Biweight midcorrelation**: A measure of similarity that is
  median-based, instead of the traditional mean-based, thus being less
  sensitive to outliers. It can be used as a robust alternative to other
  similarity metrics, such as Pearson correlation (Langfelder and
  Horvath 2012).

- **Distance correlation**: Distance correlation measures both linear
  and non-linear association between two random variables or random
  vectors (for more, see Székely et al. (2007), Székely and Rizzo
  (2009)). This is in contrast to Pearson’s correlation, which can only
  detect linear association between two random variables.

- **Percentage bend correlation**: Introduced by Wilcox (1994), it is
  based on a down-weight of a specified percentage of marginal
  observations deviating from the median (by default, 20 percent).

- **Shepherd’s Pi correlation**: Equivalent to a Spearman’s rank
  correlation after outliers removal (by means of bootstrapped
  Mahalanobis distance).

- **Blomqvist’s coefficient**: The Blomqvist’s coefficient (also
  referred to as Blomqvist’s Beta or medial correlation;
  Blomqvist, 1950) is a median-based non-parametric correlation that has
  some advantages over measures such as Spearman’s or Kendall’s
  estimates (see Shmid and Schimdt, 2006).

- **Hoeffding’s D**: The Hoeffding’s D statistic is a non-parametric
  rank based measure of association that detects more general departures
  from independence (Hoeffding 1948), including non-linear associations.
  Hoeffding’s D varies between -0.5 and 1 (if there are no tied ranks,
  otherwise it can have lower values), with larger values indicating a
  stronger relationship between the variables.

- **Gamma correlation**: The Goodman-Kruskal gamma statistic is similar
  to Kendall’s Tau coefficient. It is relatively robust to outliers and
  deals well with data that have many ties.

- **Gaussian rank correlation**: The Gaussian rank correlation estimator
  is a simple and well-performing alternative for robust rank
  correlations (Boudt et al., 2012). It is based on the Gaussian
  quantiles of the ranks.

- **Point-Biserial and biserial correlation**: Correlation coefficient
  used when one variable is continuous and the other is dichotomous
  (binary). Point-Biserial is equivalent to a Pearson’s correlation,
  while Biserial should be used when the binary variable is assumed to
  have an underlying continuity. For example, anxiety level can be
  measured on a continuous scale, but can be classified dichotomously as
  high/low.

- **Winsorized correlation**: Correlation of variables that have been
  Winsorized, i.e., transformed by limiting extreme values to reduce the
  effect of possibly spurious outliers.

- **Polychoric correlation**: Correlation between two theorised normally
  distributed continuous latent variables, from two observed ordinal
  variables.

- **Tetrachoric correlation**: Special case of the polychoric
  correlation applicable when both observed variables are dichotomous.

- **Partial correlation**: Correlation between two variables after
  adjusting for the (linear) effect of one or more variables. The
  correlation test is run on the residuals, with the degrees of freedom
  reduced by the number of covariate parameters for the methods tested
  with a *t*-statistic (Pearson, Gaussian rank, biweight, percentage
  bend, Blomqvist and gamma). With complete data, the *t*- and
  *p*-values of Pearson partial correlations then match other
  implementations such as `ppcor`. Let e\_{x.z} be the residuals from
  the linear prediction of x by z (note that this can be expanded to a
  multivariate z):

r\_{xy.z} = r\_{e\_{x.z},e\_{y.z}}

- **Multilevel correlation**: Multilevel correlations are a special case
  of partial correlations where the variable to be adjusted for is a
  factor and is included as a random effect in a mixed-effects model.

### Comparison

We will fit different types of correlations of generated data with
different link strengths and link types.

Let’s first load the required libraries for this analysis.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`correlation`](https://easystats.github.io/correlation/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`bayestestR`](https://easystats.github.io/bayestestR/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`see`](https://easystats.github.io/see/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`datawizard`](https://easystats.github.io/datawizard/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`poorman`](https://nathaneastwood.github.io/poorman/)`)`

#### Utility functions

\
`generate_results`` ``<-`` ``function``(``r``, ``n`` ``=`` ``100``, ``transformation`` ``=`` ``"none"``)`` ``{`\
`  ``data`` ``<-`` ``bayestestR``::`[`simulate_correlation`](https://easystats.github.io/bayestestR/reference/simulate_correlation.html)`(`[`round`](https://rdrr.io/r/base/Round.html)`(``n``)``, r ``=`` ``r``)`\
\
`  ``if`` ``(``transformation`` ``!=`` ``"none"``)`` ``{`\
`    ``var`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(`[`grepl`](https://rdrr.io/r/base/grep.html)`(``"("``, ``transformation``, fixed ``=`` ``TRUE``)``, ``"data$V2)"``, ``"data$V2"``)`\
`    ``transformation`` ``<-`` `[`paste0`](https://rdrr.io/r/base/paste.html)`(``transformation``, ``var``)`\
`    ``data``$``V2`` ``<-`` `[`eval`](https://rdrr.io/r/base/eval.html)`(`[`parse`](https://rdrr.io/r/base/parse.html)`(``text ``=`` ``transformation``)``)`\
`  ``}`\
\
`  ``out`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``n ``=`` ``n``, transformation ``=`` ``transformation``, r ``=`` ``r``)`\
\
`  ``out``$``Pearson`` ``<-`` `[`cor_test`](https://easystats.github.io/correlation/reference/cor_test.md)`(``data``, ``"V1"``, ``"V2"``, method ``=`` ``"pearson"``)``$``r`\
`  ``out``$``Spearman`` ``<-`` `[`cor_test`](https://easystats.github.io/correlation/reference/cor_test.md)`(``data``, ``"V1"``, ``"V2"``, method ``=`` ``"spearman"``)``$``rho`\
`  ``out``$``Kendall`` ``<-`` `[`cor_test`](https://easystats.github.io/correlation/reference/cor_test.md)`(``data``, ``"V1"``, ``"V2"``, method ``=`` ``"kendall"``)``$``tau`\
`  ``out``$``Biweight`` ``<-`` `[`cor_test`](https://easystats.github.io/correlation/reference/cor_test.md)`(``data``, ``"V1"``, ``"V2"``, method ``=`` ``"biweight"``)``$``r`\
`  ``out``$``Distance`` ``<-`` `[`cor_test`](https://easystats.github.io/correlation/reference/cor_test.md)`(``data``, ``"V1"``, ``"V2"``, method ``=`` ``"distance"``)``$``r`\
`  ``out``$``Distance`` ``<-`` `[`cor_test`](https://easystats.github.io/correlation/reference/cor_test.md)`(``data``, ``"V1"``, ``"V2"``, method ``=`` ``"distance"``)``$``r`\
\
`  ``out`\
`}`

#### Effect of Relationship Type

\
`data`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``)`\
`for`` ``(``r`` ``in`` `[`seq`](https://rdrr.io/r/base/seq.html)`(``0``, ``0.999``, length.out ``=`` ``200``)``)`` ``{`\
`  ``for`` ``(``n`` ``in`` ``100``)`` ``{`\
`    ``for`` ``(``transformation`` ``in`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`      ``"none"``,`\
`      ``"exp("``,`\
`      ``"log10(1+max(abs(data$V2))+"``,`\
`      ``"1/"``,`\
`      ``"tan("``,`\
`      ``"sin("``,`\
`      ``"cos("``,`\
`      ``"cos(2*"``,`\
`      ``"abs("``,`\
`      ``"data$V2*"``,`\
`      ``"data$V2*data$V2*"``,`\
`      ``"ifelse(data$V2>0, 1, 0)*("`\
`    ``)``)`` ``{`\
`      ``data`` ``<-`` `[`rbind`](https://rdrr.io/r/base/cbind.html)`(``data``, ``generate_results``(``r``, ``n``, transformation ``=`` ``transformation``)``)`\
`    ``}`\
`  ``}`\
`}`\
\
`data`` `[`%>%`](https://nathaneastwood.github.io/poorman/reference/pipe.html)\
`  ``datawizard``::`[`reshape_longer`](https://easystats.github.io/datawizard/reference/data_to_long.html)`(`\
`    select ``=`` ``-`[`c`](https://rdrr.io/r/base/c.html)`(``"n"``, ``"r"``, ``"transformation"``)``,`\
`    names_to ``=`` ``"Type"``,`\
`    values_to ``=`` ``"Estimation"`\
`  ``)`` `[`%>%`](https://nathaneastwood.github.io/poorman/reference/pipe.html)\
`  `[`mutate`](https://nathaneastwood.github.io/poorman/reference/mutate.html)`(``Type ``=`` `[`relevel`](https://rdrr.io/r/stats/relevel.html)`(`[`as.factor`](https://rdrr.io/r/base/factor.html)`(``Type``)``, ``"Pearson"``, ``"Spearman"``, ``"Kendall"``, ``"Biweight"``, ``"Distance"``)``)`` `[`%>%`](https://nathaneastwood.github.io/poorman/reference/pipe.html)\
`  `[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``r``, y ``=`` ``Estimation``, fill ``=`` ``Type``)``)`` ``+`\
`  `[`geom_smooth`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``color ``=`` ``Type``)``, method ``=`` ``"loess"``, alpha ``=`` ``0``, na.rm ``=`` ``TRUE``)`` ``+`\
`  `[`geom_vline`](https://ggplot2.tidyverse.org/reference/geom_abline.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``xintercept ``=`` ``0.5``)``, linetype ``=`` ``"dashed"``)`` ``+`\
`  `[`geom_hline`](https://ggplot2.tidyverse.org/reference/geom_abline.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``yintercept ``=`` ``0.5``)``, linetype ``=`` ``"dashed"``)`` ``+`\
`  `[`guides`](https://ggplot2.tidyverse.org/reference/guides.html)`(``colour ``=`` `[`guide_legend`](https://ggplot2.tidyverse.org/reference/guide_legend.html)`(``override.aes ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``alpha ``=`` ``1``)``)``)`` ``+`\
`  ``see``::`[`theme_modern`](https://easystats.github.io/see/reference/theme_modern.html)`(``)`` ``+`\
`  `[`scale_color_flat_d`](https://easystats.github.io/see/reference/scale_color_flat.html)`(``palette ``=`` ``"rainbow"``)`` ``+`\
`  `[`scale_fill_flat_d`](https://easystats.github.io/see/reference/scale_color_flat.html)`(``palette ``=`` ``"rainbow"``)`` ``+`\
`  `[`guides`](https://ggplot2.tidyverse.org/reference/guides.html)`(``colour ``=`` `[`guide_legend`](https://ggplot2.tidyverse.org/reference/guide_legend.html)`(``override.aes ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``alpha ``=`` ``1``)``)``)`` ``+`\
`  `[`facet_wrap`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)`(``~``transformation``)`

![Twelve-panel line plot, one panel per transformation of the
relationship. Each panel shows smoothed correlation estimates of five
methods against the true r, with dashed reference lines at
0.5.](types_files/figure-html/unnamed-chunk-4-1.png)

\
`model`` ``<-`` ``data`` `[`%>%`](https://nathaneastwood.github.io/poorman/reference/pipe.html)\
`  ``datawizard``::`[`reshape_longer`](https://easystats.github.io/datawizard/reference/data_to_long.html)`(`\
`    select ``=`` ``-`[`c`](https://rdrr.io/r/base/c.html)`(``"n"``, ``"r"``, ``"transformation"``)``,`\
`    names_to ``=`` ``"Type"``,`\
`    values_to ``=`` ``"Estimation"`\
`  ``)`` `[`%>%`](https://nathaneastwood.github.io/poorman/reference/pipe.html)\
`  `[`lm`](https://rdrr.io/r/stats/lm.html)`(``r`` ``~`` ``Type`` ``/`` ``Estimation``, data ``=`` ``.``)`` `[`%>%`](https://nathaneastwood.github.io/poorman/reference/pipe.html)\
`  ``parameters``::`[`parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)`(``)`\
\
[`arrange`](https://nathaneastwood.github.io/poorman/reference/arrange.html)`(``model``[``6``:``10``, ``]``, `[`desc`](https://nathaneastwood.github.io/poorman/reference/desc.html)`(``Coefficient``)``)`

    > Parameter                    | Coefficient |   SE |       95% CI | t(11903) |      p
    > ------------------------------------------------------------------------------------
    > Type [Distance] × Estimation |        0.90 | 0.02 | [0.86, 0.95] |    40.14 | < .001
    > Type [Kendall] × Estimation  |        0.66 | 0.02 | [0.62, 0.70] |    32.07 | < .001
    > Type [Biweight] × Estimation |        0.53 | 0.02 | [0.50, 0.57] |    29.24 | < .001
    > Type [Spearman] × Estimation |        0.51 | 0.02 | [0.48, 0.54] |    31.70 | < .001
    > Type [Pearson] × Estimation  |        0.44 | 0.02 | [0.41, 0.47] |    26.49 | < .001

As we can see, **distance** correlation is able to capture the strength
even for severely non-linear relationships.

## References

Bishara, Anthony J., and James B. Hittner. 2017. “Confidence Intervals
for Correlations When Data Are Not Normal.” *Behavior Research Methods*
49 (1): 294–309. <https://doi.org/10.3758/s13428-016-0702-8>.

Fieller, Edgar C., Herman O. Hartley, and Egon S. Pearson. 1957. “Tests
for Rank Correlation Coefficients. i.” *Biometrika* 44 (3/4): 470–81.
<https://doi.org/10.1093/biomet/48.1-2.29>.

Langfelder, Peter, and Steve Horvath. 2012. “Fast r Functions for Robust
Correlations and Hierarchical Clustering.” *Journal of Statistical
Software* 46 (11). <https://www.jstatsoft.org/v46/i11/>.

R Core Team. 2019. *R: A Language and Environment for Statistical
Computing*. R Foundation for Statistical Computing.
<https://www.R-project.org/>.

Székely, Gábor J., and Maria L. Rizzo. 2009. “Brownian Distance
Covariance.” *The Annals of Applied Statistics* 3 (4): 1236–65.

Székely, Gábor J., Maria L. Rizzo, and Nail K. Bakirov. 2007. “Measuring
and Testing Dependence by Correlation of Distances.” *The Annals of
Statistics* 35 (6): 2769–94.
