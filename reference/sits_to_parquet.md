# Export a sits tibble to the Parquet format

Writes training samples to a Parquet file. The layout is long: one row
per sample and date. Time series become plain columns.

The footer holds two metadata blocks. The `sits` key carries the S3
class, the column order, the band order and the nested column names. The
`geo` key follows GeoParquet 1.1, so GDAL and QGIS read the file as
points.

A WKB `geometry` column is derived from the coordinates. It is ignored
on read.

`predicted` and `base_data` stay nested. Their row count does not follow
the number of dates.

## Usage

``` r
sits_to_parquet(data, file)

# S3 method for class 'sits'
sits_to_parquet(data, file)

# S3 method for class 'tbl_df'
sits_to_parquet(data, file)

# Default S3 method
sits_to_parquet(data, file)
```

## Arguments

- data:

  Time series (tibble of class "sits").

- file:

  Full path of the exported file (valid file name with extension
  ".parquet").

## Value

Called for side effects; returns `file` invisibly.

## Note

Requires the `arrow` and `jsonlite` packages.

## See also

[`sits_from_parquet`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md)

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_as_terra()`](https://e-sensing.github.io/sits/reference/sits_as_terra.md),
[`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md),
[`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md),
[`sits_from_parquet()`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md),
[`sits_sf_to_tibble()`](https://e-sensing.github.io/sits/reference/sits_sf_to_tibble.md),
[`sits_timeseries_to_csv()`](https://e-sensing.github.io/sits/reference/sits_timeseries_to_csv.md),
[`sits_to_csv()`](https://e-sensing.github.io/sits/reference/sits_to_csv.md),
[`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md),
[`sits_to_xlsx()`](https://e-sensing.github.io/sits/reference/sits_to_xlsx.md)

## Author

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    parquet_file <- paste0(tempdir(), "/samples.parquet")
    sits_to_parquet(samples_modis_ndvi, file = parquet_file)
    samples <- sits_from_parquet(parquet_file)
}
```
