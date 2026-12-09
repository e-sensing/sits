# Replace NA values by linear interpolation

Remove NA by linear interpolation

## Usage

``` r
impute_linear(data = NULL)
```

## Arguments

- data:

  A time series vector or matrix

## Value

A set of filtered time series using the imputation function.

## See also

Other imputation:
[`impute_mean()`](https://e-sensing.github.io/sits/reference/impute_mean.md),
[`impute_mean_window()`](https://e-sensing.github.io/sits/reference/impute_mean_window.md),
[`impute_median()`](https://e-sensing.github.io/sits/reference/impute_median.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
# fill NA values in a time series by linear interpolation
impute_linear(c(1, 2, NA, 4, NA, 6))
#> [1] 1 2 3 4 5 6
```
