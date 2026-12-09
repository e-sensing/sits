# Read a sits tibble from the Parquet format

Reads a file written by
[`sits_to_parquet`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md)
and rebuilds the tibble, with its S3 class, column order and nested
series.

Files written by other programs have no `sits` block. The class is then
inferred from the columns. The file must hold `longitude`, `latitude`,
`start_date`, `end_date` and `label`. Other files are refused. Inference
resolves `sits`, `sits_cluster`, `patterns`, `embeddings` and
`som_clean_samples`. A column named `Index` is read as a time index.

Two rules are assumed: bands named `EMB*` mean embeddings, and a column
named `cluster` means a clustered set.

Files from another layout version are read, not refused. A warning is
raised.

The file may be an HTTP or HTTPS URL. The server must accept byte
ranges. The footer is fetched first and the file is checked from it, so
a file that is not a sits sample set is refused before any data is
transferred. The data is downloaded next, to a temporary file. The size
is reported before the download.

## Usage

``` r
sits_from_parquet(file, ..., timeout = getOption("timeout"))
```

## Arguments

- file:

  Full path or URL of the file to read (valid file name with extension
  ".parquet").

- ...:

  Additional parameters to be passed to the request package by the steps
  that read an URL, the footer and the data alike.

- timeout:

  Seconds each request to an URL may take. Ignored for a local file.

## Value

Time series (tibble of class "sits").

## Note

Requires the `arrow` and `jsonlite` packages.

## See also

[`sits_to_parquet`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md)

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_as_terra()`](https://e-sensing.github.io/sits/reference/sits_as_terra.md),
[`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md),
[`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md),
[`sits_sf_to_tibble()`](https://e-sensing.github.io/sits/reference/sits_sf_to_tibble.md),
[`sits_timeseries_to_csv()`](https://e-sensing.github.io/sits/reference/sits_timeseries_to_csv.md),
[`sits_to_csv()`](https://e-sensing.github.io/sits/reference/sits_to_csv.md),
[`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md),
[`sits_to_parquet()`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md),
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
