# Remove NA using median

Remove NA using median

## Usage

``` r
impute_median(data = NULL)
```

## Arguments

- data:

  A time series vector or matrix

## Value

A set of filtered time series using the imputation function.

## See also

Other imputation:
[`impute_linear()`](https://e-sensing.github.io/sits/reference/impute_linear.md),
[`impute_mean()`](https://e-sensing.github.io/sits/reference/impute_mean.md),
[`impute_mean_window()`](https://e-sensing.github.io/sits/reference/impute_mean_window.md)

## Author

Felipe Carlos, <efelipecarlos@gmail.com>

## Examples

``` r
# fill NA values in a time series with the median
impute_median(c(1, 2, NA, 4, NA, 6))
#> [1] 1 2 3 4 3 6
```
