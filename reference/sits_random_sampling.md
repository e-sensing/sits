# Sampling random points in a data cube

Takes a random sample of locations in a data cube

## Usage

``` r
sits_random_sampling(
  cube,
  n_samples = 10000,
  multicores = 2L,
  memsize = 2L,
  progress = TRUE
)
```

## Arguments

- cube:

  Data cube

- n_samples:

  Number of points to be sampled

- multicores:

  Number of cores that will be used to sample the images in parallel.

- memsize:

  Memory available for sampling.

- progress:

  Show progress bar? Default is TRUE.

## Value

samples sf objects with sample locations

## See also

Other training data:
[`sits_confidence_sampling()`](https://e-sensing.github.io/sits/reference/sits_confidence_sampling.md),
[`sits_geo_dist()`](https://e-sensing.github.io/sits/reference/sits_geo_dist.md),
[`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md),
[`sits_patterns()`](https://e-sensing.github.io/sits/reference/sits_patterns.md),
[`sits_reduce_imbalance()`](https://e-sensing.github.io/sits/reference/sits_reduce_imbalance.md),
[`sits_sample()`](https://e-sensing.github.io/sits/reference/sits_sample.md),
[`sits_sampling_design()`](https://e-sensing.github.io/sits/reference/sits_sampling_design.md),
[`sits_stratified_sampling()`](https://e-sensing.github.io/sits/reference/sits_stratified_sampling.md),
[`sits_uncertainty_sampling()`](https://e-sensing.github.io/sits/reference/sits_uncertainty_sampling.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    # sample for data cube
    samples <- sits_random_sampling(
        cube = cube,
        n_samples = 100
    )
}
```
