# Retrieval of sample locations by strata for a classified cube

This function can be used in two ways: (a) When the parameter
"sampling_design" is available, its takes the cube with different labels
and a column for the sampling design table with a number of samples per
class and allocates a set of locations for each class.

\(b\) When the parameter "sampling_design" is not provided, the method
selects a set of locations based on a classified cube based on the
parameter "samples_per_class". This parameter should either be a named
vector (names are the labels of the cube) or a single value. In the
latter case, the same value is used to retrieve the samples for all
classes.

## Usage

``` r
sits_stratified_sampling(
  cube,
  sampling_design = NULL,
  alloc = "alloc_prop",
  samples_per_class = 100,
  overhead = 1.2,
  multicores = 2L,
  memsize = 2L,
  shp_file = NULL,
  progress = TRUE,
  seed = NULL
)
```

## Arguments

- cube:

  Classified cube

- sampling_design:

  Result of sits_sampling_design

- alloc:

  Allocation method chosen

- samples_per_class:

  Number of samples per class (in case sampling_design is NULL). Either
  a single integer (applied to all classes) or a named integer vector.
  When named, names must be valid class labels of the cube but do not
  need to cover all classes — only the listed classes will be sampled.

- overhead:

  Additional percentage to account for border points

- multicores:

  Number of cores that will be used to sample the images in parallel.

- memsize:

  Memory available for sampling.

- shp_file:

  Name of shapefile to be saved (optional)

- progress:

  Show progress bar? Default is TRUE.

- seed:

  Integer seed for the random numbers. The same seed gives the same
  result.

## Value

samples Point sf object with required samples and label

## See also

Other training data:
[`sits_confidence_sampling()`](https://e-sensing.github.io/sits/reference/sits_confidence_sampling.md),
[`sits_geo_dist()`](https://e-sensing.github.io/sits/reference/sits_geo_dist.md),
[`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md),
[`sits_patterns()`](https://e-sensing.github.io/sits/reference/sits_patterns.md),
[`sits_random_sampling()`](https://e-sensing.github.io/sits/reference/sits_random_sampling.md),
[`sits_reduce_imbalance()`](https://e-sensing.github.io/sits/reference/sits_reduce_imbalance.md),
[`sits_sample()`](https://e-sensing.github.io/sits/reference/sits_sample.md),
[`sits_sampling_design()`](https://e-sensing.github.io/sits/reference/sits_sampling_design.md),
[`sits_uncertainty_sampling()`](https://e-sensing.github.io/sits/reference/sits_uncertainty_sampling.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

Felipe Carlos, <efelipecarlos@gmail.com>

Felipe Carvalho, <felipe.carvalho@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # create a random forest model
    rfor_model <- sits_train(samples_modis_ndvi, sits_rfor())
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    # classify a data cube
    probs_cube <- sits_classify(
        data = cube, ml_model = rfor_model, output_dir = tempdir()
    )
    # label the probability cube
    label_cube <- sits_label_classification(
        probs_cube,
        output_dir = tempdir()
    )
    # Option 1 - select samples based on sampling design
    # estimated UA for classes
    expected_ua <- c(
        Cerrado = 0.95, Forest = 0.95,
        Pasture = 0.95, Soy_Corn = 0.95
    )
    # design sampling
    sampling_design <- sits_sampling_design(label_cube, expected_ua)
    # select samples using the sampling design
    samples <- sits_stratified_sampling(
        label_cube,
        sampling_design = sampling_design,
        alloc = "alloc_prop"
    )
    # Option 2 - Select samples based on a fixed number of samples per class
    samples <- sits_stratified_sampling(
        label_cube,
        samples_per_class = 100
    )
}
```
