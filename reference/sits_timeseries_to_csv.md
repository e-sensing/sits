# Export a a full sits tibble to the CSV format

Converts metadata and data from a sits tibble to a CSV file. The CSV
file will not contain the actual time series. Its columns will be the
same as those of a CSV file used to retrieve data from ground
information ("latitude", "longitude", "start_date", "end_date", "cube",
"label"), plus the all the time series for each data

## Usage

``` r
sits_timeseries_to_csv(data, file = NULL)
```

## Arguments

- data:

  Time series (tibble of class "sits").

- file:

  Full path of the exported CSV file (valid file name with extension
  ".csv").

## Value

Return data.frame with CSV columns (optional)

## See also

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_as_terra()`](https://e-sensing.github.io/sits/reference/sits_as_terra.md),
[`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md),
[`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md),
[`sits_from_parquet()`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md),
[`sits_sf_to_tibble()`](https://e-sensing.github.io/sits/reference/sits_sf_to_tibble.md),
[`sits_to_csv()`](https://e-sensing.github.io/sits/reference/sits_to_csv.md),
[`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md),
[`sits_to_parquet()`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md),
[`sits_to_xlsx()`](https://e-sensing.github.io/sits/reference/sits_to_xlsx.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
csv_ts <- sits_timeseries_to_csv(cerrado_2classes)
csv_file <- paste0(tempdir(), "/cerrado_2classes_ts.csv")
sits_timeseries_to_csv(cerrado_2classes, file = csv_file)
```
