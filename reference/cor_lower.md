# Return the upper or lower triangular part

Return the upper or lower triangular part of the correlation matrix.

## Usage

``` r
cor_lower(x, diag = FALSE, ...)
```

## Arguments

- x:

  A correlation object.

- diag:

  Should the diagonal be included?

- ...:

  Other arguments to be passed to or from other functions.

## Value

An object of the same class as `x` (an `easycorrelation` data frame)
that keeps only the rows of one triangle of the correlation matrix. The
diagonal rows are kept if `diag = TRUE`. All columns and attributes of
`x` are kept.

## Examples

``` r
x <- correlation(mtcars, redundant = TRUE) # Generate full matrix
x <- cor_lower(x)

if (require("ggplot2")) {
  ggplot(x, aes(x = Parameter2, y = Parameter1, fill = r)) +
    geom_tile()
}
#> Loading required package: ggplot2


# Sorted
x <- correlation(mtcars, redundant = TRUE) # Generate full matrix
x <- cor_sort(x)
x <- cor_lower(x)

if (require("ggplot2")) {
  ggplot(x, aes(x = Parameter2, y = Parameter1, fill = r)) +
    geom_tile()
}
```
