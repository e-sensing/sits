# Describe a collection of sits as a HuggingFace dataset

Data cubes shared on HuggingFace are described by a `"sits/sits.yml"`
file in the dataset repository, which `sits` reads to open the dataset.

This function writes that description from a collection registered in
`sits` (see
[`sits_list_collections`](https://e-sensing.github.io/sits/reference/sits_list_collections.md)),
which is useful when a dataset shares images of a known collection
(e.g., images of `"SENTINEL-2-L2A"` downloaded from `"MPC"`).

The description of a collection is written as the dataset needs it: the
bands are named as `sits` names them in the images, and the properties
used by `sits` to reach the provider are not written, as `sits` defines
them when it registers a dataset.

## Usage

``` r
sits_config_to_hf(source, collection, bands = NULL, output_dir = NULL)
```

## Arguments

- source:

  Data source.

- collection:

  Image collection.

- bands:

  Bands shared in the dataset (default is all of them).

- output_dir:

  Directory where the file `"sits/sits.yml"` is written (optional). When
  not informed, the collection definition is only returned.

## Value

Collection definition of the dataset.

## Note

A dataset must describe only the bands it holds, and the resolution of
each band is the one the collection declares. If you need to describe a
regularized cube, or cube with custom bands, use
[`sits_to_hf`](https://e-sensing.github.io/sits/reference/sits_to_hf.md).

## See also

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_as_terra()`](https://e-sensing.github.io/sits/reference/sits_as_terra.md),
[`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md),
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
    # describe a collection as a HuggingFace dataset
    sits_config_to_hf(
        source     = "MPC",
        collection = "SENTINEL-2-L2A",
        bands      = c("B02", "B03", "B04", "B08"),
        output_dir = tempdir()
    )
}
```
