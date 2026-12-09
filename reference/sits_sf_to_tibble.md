# Convert an sf POINT object to a sits tibble

Takes an sf object with POINT geometry and produces a sits tibble

## Usage

``` r
sits_sf_to_tibble(
  sf_object,
  start_date = NULL,
  end_date = NULL,
  label = NULL,
  crs = "EPSG:4326"
)
```

## Arguments

- sf_object:

  An sf object with POINT geometry optionally containing `start_date`,
  `end_date`, and `label` columns.

- start_date:

  Start date for the samples

- end_date:

  End date for the samples

- label:

  Common label for the samples

- crs:

  CRS to reproject coordinates to before extracting lon/lat (default:
  `"EPSG:4326"`).

## Value

A sits tibble.

## See also

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_as_terra()`](https://e-sensing.github.io/sits/reference/sits_as_terra.md),
[`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md),
[`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md),
[`sits_from_parquet()`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md),
[`sits_timeseries_to_csv()`](https://e-sensing.github.io/sits/reference/sits_timeseries_to_csv.md),
[`sits_to_csv()`](https://e-sensing.github.io/sits/reference/sits_to_csv.md),
[`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md),
[`sits_to_parquet()`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md),
[`sits_to_xlsx()`](https://e-sensing.github.io/sits/reference/sits_to_xlsx.md)

## Examples

``` r
if (sits_run_examples()) {
    # build an sf POINT object with start_date, end_date and label columns
    sf_object <- sits_as_sf(cerrado_2classes)
    # convert the sf object back into a sits tibble
    samples <- sits_sf_to_tibble(sf_object)
}
```
