# Get time series from a Parquet file of samples

Reads a Parquet file of samples and extracts the time series of each
sample from the cube.

The file is read with
[`sits_from_parquet`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md),
which collapses the long layout to one row per sample. A point is never
extracted twice. Series already in the file are discarded.

## Usage

``` r
# S3 method for class 'parquet'
sits_get_data(
  cube,
  samples,
  ...,
  bands = NULL,
  crs = "EPSG:4326",
  impute_fn = impute_linear(),
  multicores = 2L,
  progress = FALSE
)
```

## Arguments

- cube:

  Data cube from which data is to be retrieved.

- samples:

  Path to a Parquet file with sample locations.

- ...:

  Other parameters for specific types of samples.

- bands:

  Bands to be retrieved - optional.

- crs:

  Default crs for the samples.

- impute_fn:

  Imputation function to remove NA.

- multicores:

  Number of threads to process the time series.

- progress:

  Show progress bar?

## Value

Time series (tibble of class "sits").

## Note

Requires the `arrow` and `jsonlite` packages.

## Author

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = system.file("extdata/raster/mod13q1", package = "sits")
    )
    # samples inside the cube, written to a Parquet file
    csv_file <- system.file("extdata/samples/samples_sinop_crop.csv",
        package = "sits"
    )
    samples_csv <- sits_get_data(cube, samples = csv_file)
    parquet_file <- paste0(tempdir(), "/samples.parquet")
    sits_to_parquet(samples_csv, file = parquet_file)
    samples <- sits_get_data(cube, samples = parquet_file)
}
```
