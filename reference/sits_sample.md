# Sample a time series

Takes samples from a sits tibble returns a new tibble. For a given field
as a group criterion, this new tibble contains a percentage of the total
number of samples per group. If frac \> 1 , all sampling will be done
with replacement. The parameter `min_samples_class` sets a lower bound
on the number of samples per class. For each class, the number of
samples is the maximum of `floor(frac * n_class)` and
`min_samples_class`.

## Usage

``` r
sits_sample(
  data,
  frac = 0.2,
  oversample = TRUE,
  min_samples_class = 0L,
  seed = NULL
)
```

## Arguments

- data:

  Sits time series tibble

- frac:

  Percentage of samples to extract (range: 0.0 to 2.0, default = 0.2)

- oversample:

  Logical: oversample classes with small number of samples? (TRUE/FALSE)

- min_samples_class:

  Minimum number of samples per class (integer, default = 0). Overrides
  the number of samples obtained by `frac` when the latter is smaller.
  If `oversample` is FALSE, classes with fewer samples than
  `min_samples_class` return all their samples.

- seed:

  Integer seed for the random numbers. The same seed gives the same
  result.

## Value

A sits tibble with a fixed quantity of samples.

## See also

Other training data:
[`sits_confidence_sampling()`](https://e-sensing.github.io/sits/reference/sits_confidence_sampling.md),
[`sits_geo_dist()`](https://e-sensing.github.io/sits/reference/sits_geo_dist.md),
[`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md),
[`sits_patterns()`](https://e-sensing.github.io/sits/reference/sits_patterns.md),
[`sits_random_sampling()`](https://e-sensing.github.io/sits/reference/sits_random_sampling.md),
[`sits_reduce_imbalance()`](https://e-sensing.github.io/sits/reference/sits_reduce_imbalance.md),
[`sits_sampling_design()`](https://e-sensing.github.io/sits/reference/sits_sampling_design.md),
[`sits_stratified_sampling()`](https://e-sensing.github.io/sits/reference/sits_stratified_sampling.md),
[`sits_uncertainty_sampling()`](https://e-sensing.github.io/sits/reference/sits_uncertainty_sampling.md)

## Author

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
# Retrieve a set of time series with 2 classes
data(cerrado_2classes)
# Print the labels of the resulting tibble
summary(cerrado_2classes)
#> # A tibble: 2 × 3
#>   label   count  prop
#>   <chr>   <int> <dbl>
#> 1 Cerrado   400 0.536
#> 2 Pasture   346 0.464
# Sample by fraction
data_02 <- sits_sample(cerrado_2classes, frac = 0.2)
# Print the labels
summary(data_02)
#> # A tibble: 2 × 3
#>   label   count  prop
#>   <chr>   <int> <dbl>
#> 1 Cerrado    80 0.537
#> 2 Pasture    69 0.463
# Sample by fraction, with at least 50 samples per class
data_min <- sits_sample(cerrado_2classes, frac = 0.05,
                        min_samples_class = 50)
summary(data_min)
#> # A tibble: 2 × 3
#>   label   count  prop
#>   <chr>   <int> <dbl>
#> 1 Cerrado    50   0.5
#> 2 Pasture    50   0.5
# The same seed gives the same samples
data_seed <- sits_sample(cerrado_2classes, frac = 0.2, seed = 42L)
# The same samples as set.seed(42L) before the call without a seed
set.seed(42L)
data_set <- sits_sample(cerrado_2classes, frac = 0.2)
identical(data_seed, data_set)
#> [1] TRUE
```
