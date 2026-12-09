# Convert a data cube into a Spatial Raster object from terra

Uses the information about files, bands and dates in a data cube to
produce an object of class `terra`. User has to select a tile and a date
from the data cube. By default, all bands are included in the `terra`
object. Users can select bands.

## Usage

``` r
sits_as_terra(cube, tile = cube[1L, ]$tile, ...)

# S3 method for class 'raster_cube'
sits_as_terra(cube, tile = cube[1L, ]$tile, ..., bands = NULL, date = NULL)

# S3 method for class 'probs_cube'
sits_as_terra(cube, tile = cube[1L, ]$tile, ...)

# S3 method for class 'class_cube'
sits_as_terra(cube, tile = cube[1L, ]$tile, ...)

# S3 method for class 'variance_cube'
sits_as_terra(cube, tile = cube[1L, ]$tile, ...)

# S3 method for class 'uncertainty_cube'
sits_as_terra(cube, tile = cube[1L, ]$tile, ...)
```

## Arguments

- cube:

  A sits cube.

- tile:

  Tile of the data cube.

- ...:

  Other parameters for specific types of data cubes.

- bands:

  Bands of the data cube to be part of `terra` object.

- date:

  Date of the data cube to be part of `terra` object.

## Value

An SpatRasterDataset object from `terra` in case of a raster cube; a
SpatRaster otherwise.

## See also

Other data conversion:
[`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md),
[`sits_as_stars()`](https://e-sensing.github.io/sits/reference/sits_as_stars.md),
[`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md),
[`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md),
[`sits_from_parquet()`](https://e-sensing.github.io/sits/reference/sits_from_parquet.md),
[`sits_sf_to_tibble()`](https://e-sensing.github.io/sits/reference/sits_sf_to_tibble.md),
[`sits_timeseries_to_csv()`](https://e-sensing.github.io/sits/reference/sits_timeseries_to_csv.md),
[`sits_to_csv()`](https://e-sensing.github.io/sits/reference/sits_to_csv.md),
[`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md),
[`sits_to_parquet()`](https://e-sensing.github.io/sits/reference/sits_to_parquet.md),
[`sits_to_xlsx()`](https://e-sensing.github.io/sits/reference/sits_to_xlsx.md)

## Author

Gilberto Camara, <gilberto.camara.inpe@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # convert sits cube to an sf object (polygon)
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    spat_raster <- sits_as_terra(cube)
}
```
