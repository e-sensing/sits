# Remove NA using mean

Remove NA using mean

## Usage

``` r
impute_mean(data = NULL)
```

## Arguments

- data:

  A time series vector or matrix

## Value

A set of filtered time series using the imputation function.

## See also

Other imputation:
[`impute_linear()`](https://e-sensing.github.io/sits/reference/impute_linear.md),
[`impute_mean_window()`](https://e-sensing.github.io/sits/reference/impute_mean_window.md),
[`impute_median()`](https://e-sensing.github.io/sits/reference/impute_median.md)

## Author

Felipe Carlos, <efelipecarlos@gmail.com>

## Examples

``` r
# fill NA values in a time series with the mean
impute_mean(c(1, 2, NA, 4, NA, 6))
#> [1] 1.00 2.00 3.25 4.00 3.25 6.00
```
