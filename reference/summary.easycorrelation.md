# Summarize correlation results as a matrix

Reshapes the output of
[`correlation()`](https://easystats.github.io/correlation/reference/correlation.md)
into a correlation matrix, stored as a data frame. By default, the
matrix holds the correlation coefficient. With `target`, it holds any
other column of the output, such as the p-values or the number of
observations. The other columns are kept as attributes of the matrix.

## Usage

``` r
# S3 method for class 'easycorrelation'
summary(object, redundant = FALSE, target = NULL, ...)
```

## Arguments

- object:

  An object returned by
  [`correlation()`](https://easystats.github.io/correlation/reference/correlation.md).

- redundant:

  Should the matrix be square, with redundant (mirrored) cells filled?
  Ignored if `data2` was used in
  [`correlation()`](https://easystats.github.io/correlation/reference/correlation.md).

- target:

  Name of the column of `object` to put in the matrix, for example
  `"p"`, `"CI_low"`, `"n_Obs"` or `"t"`. By default, the correlation
  coefficient (`"r"`, `"rho"`, `"tau"`, ...).

- ...:

  Additional attributes to set on the returned matrix.

## Value

A data frame of class `easycormatrix` with a `Parameter` column naming
the rows (and a `Group` column for grouped results) and one column for
each variable in the matrix. Unless `redundant = TRUE`, only one
triangle is kept, so the first variable has no column and the last has
no row. The cells hold the values of the `target` column.

## Examples

``` r
results <- correlation(iris)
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

# p-values and number of observations as matrices
summary(results, target = "p")
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter    | Petal.Width | Petal.Length | Sepal.Width
#> -------------------------------------------------------
#> Sepal.Length |        0.00 |         0.00 |        0.15
#> Sepal.Width  |        0.00 |         0.00 |            
#> Petal.Length |        0.00 |              |            
#> 
#> p-value adjustment method: Holm (1979)
summary(results, target = "n_Obs")
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter    | Petal.Width | Petal.Length | Sepal.Width
#> -------------------------------------------------------
#> Sepal.Length |   150.00*** |    150.00*** |      150.00
#> Sepal.Width  |   150.00*** |    150.00*** |            
#> Petal.Length |   150.00*** |              |            
#> 
#> p-value adjustment method: Holm (1979)
```
