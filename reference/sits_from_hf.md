# Read data cubes, samples and models shared on HuggingFace

Reads data shared in a HuggingFace repository. The content of the
repository defines what is read:

- **data cubes**: datasets describing a collection in a
  `"sits/sits.yml"` file (see
  [`sits_to_hf`](https://e-sensing.github.io/sits/reference/sits_to_hf.md)).
  The images selected are downloaded to `output_dir` and a local data
  cube is returned;

- **samples**: time series saved as `".rds"` (e.g., by
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)) or `".parquet"`
  files (see
  [`sits_to_parquet`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md));

- **models**: models trained by
  [`sits_train`](https://e-sensing.github.io/sits/reference/sits_train.md)
  and saved as `".rds"` files.

When `file` is not informed, a repository with a `"sits/sits.yml"` file
is read as a data cube. Otherwise, the repository must have a single
`".rds"` or `".parquet"` file. When there are many, choose one using
`file`.

## Usage

``` r
sits_from_hf(
  repo,
  file = NULL,
  ...,
  type = "dataset",
  bands = NULL,
  tiles = NULL,
  roi = NULL,
  crs = NULL,
  start_date = NULL,
  end_date = NULL,
  output_dir = NULL,
  n_tries = 3L,
  multicores = 2L,
  progress = TRUE
)
```

## Arguments

- repo:

  HuggingFace repository (`"<user>/<repository>"`).

- file:

  File to be read in the repository (optional).

- ...:

  Other parameters to read data cubes: `labels` and `version` select
  results produced by `sits` (e.g., probabilities).

- type:

  Type of the repository: `"dataset"` (default) or `"model"`. Data cubes
  are always shared in datasets.

- bands:

  Bands to be selected in the data cube (optional).

- tiles:

  Tiles to be selected in the data cube (optional).

- roi:

  Region of interest to be selected in the data cube (optional).

- crs:

  The Coordinate Reference System (CRS) of the roi.

- start_date:

  start date of the data cube

- end_date:

  end date of the data cube

- output_dir:

  Directory where the images of the data cube are saved (required for
  data cubes).

- n_tries:

  Number of attempts to download the same image.

- multicores:

  Number of cores for parallel downloading.

- progress:

  Logical: show progress bar?

## Value

A data cube with local images, a set of samples (tibble of class
"sits"), or a model (class "sits_model").

## Note

HuggingFace limits the number of files a user requests in windows of
five minutes. Reading the images of a remote data cube requests the same
images many times, which quickly consumes these limits. For this reason,
`sits_from_hf` downloads the images of the data cube, requesting each
one of them only once, in batches that fit the requests available. When
no request is available, the download waits the next window. Images
already downloaded in `output_dir` are not requested again, so an
interrupted download is resumed by calling `sits_from_hf` again.

To access private repositories, the HuggingFace access token must be set
in the `HF_TOKEN` environment variable.

## See also

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_as_terra()`](https://e-sensing.github.io/sits/reference/sits_as_terra.md),
[`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md),
[`sits_from_parquet()`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md),
[`sits_sf_to_tibble()`](https://e-sensing.github.io/sits/reference/sits_sf_to_tibble.md),
[`sits_timeseries_to_csv()`](https://e-sensing.github.io/sits/reference/sits_timeseries_to_csv.md),
[`sits_to_csv()`](https://e-sensing.github.io/sits/reference/sits_to_csv.md),
[`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md),
[`sits_to_parquet()`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md),
[`sits_to_xlsx()`](https://e-sensing.github.io/sits/reference/sits_to_xlsx.md)

## Author

Felipe Carlos, <efelipecarlos@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # download a data cube shared in a HuggingFace dataset
    cube <- sits_from_hf(
        repo = "felipemcarlos/sits_mod13q1_sinop",
        output_dir = tempdir()
    )
}
```
