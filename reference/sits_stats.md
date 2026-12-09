# Obtain statistics for all sample bands

Most machine learning algorithms require data to be normalized. This
applies to the "SVM" method and to all deep learning ones. To normalize
the predictors, it is necessary to extract the statistics of each band
of the samples. This function computes the 2 of the distribution of each
band of the samples. This values are used as minimum and maximum values
in the normalization operation performed by the sits_pred_normalize()
function.

## Usage

``` r
sits_stats(samples)
```

## Arguments

- samples:

  Time series samples uses as training data.

## Value

A list with the 2 training data.

## See also

Other predictor helpers:
[`sits_pred_features()`](https://e-sensing.github.io/sits/reference/sits_pred_features.md),
[`sits_pred_normalize()`](https://e-sensing.github.io/sits/reference/sits_pred_normalize.md),
[`sits_pred_references()`](https://e-sensing.github.io/sits/reference/sits_pred_references.md),
[`sits_pred_sample()`](https://e-sensing.github.io/sits/reference/sits_pred_sample.md),
[`sits_predictors()`](https://e-sensing.github.io/sits/reference/sits_predictors.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    stats <- sits_stats(samples_modis_ndvi)
}
```
