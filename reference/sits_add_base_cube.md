# Add base maps to a time series data cube

This function add base maps to time series data cube. Base maps have
information that is stable in time (e.g, DEM) which provide relevant
information for modelling and classification.

To add a base cube to an existing data cube, they should share the same
sensor, resolution, bounding box, timeline, and have different bands.

## Usage

``` r
sits_add_base_cube(cube1, cube2)
```

## Arguments

- cube1:

  Data cube (tibble of class "raster_cube") .

- cube2:

  Data cube (tibble of class "dem_cube") .

## Value

a merged data cube with the inclusion of a base_info tibble

## See also

Other data cube management:
[`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md),
[`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md),
[`sits_cube_replace_path()`](https://e-sensing.github.io/sits/reference/sits_cube_replace_path.md),
[`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md),
[`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md),
[`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md),
[`sits_roi_to_tiles()`](https://e-sensing.github.io/sits/reference/sits_roi_to_tiles.md),
[`sits_tiles_to_roi()`](https://e-sensing.github.io/sits/reference/sits_tiles_to_roi.md)

## Author

Felipe Carlos, <efelipecarlos@gmail.com>

Felipe Carvalho, <felipe.carvalho@inpe.br>

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    s2_cube <- sits_cube(
        source = "MPC",
        collection = "SENTINEL-2-L2A",
        tiles = "18HYE",
        bands = c("B8A", "CLOUD"),
        start_date = "2022-01-01",
        end_date = "2022-03-31"
    )
    output_dir <- paste0(tempdir(), "/reg")
    if (!dir.exists(output_dir)) {
        dir.create(output_dir)
    }
    dem_cube <- sits_cube(
        source = "MPC",
        collection = "COP-DEM-GLO-30",
        tiles = "18HYE",
        bands = "ELEVATION"
    )
    s2_reg <- sits_regularize(
        cube = s2_cube,
        period = "P1M",
        res = 240,
        output_dir = output_dir,
        multicores = 2,
        memsize = 4
    )
    dem_reg <- sits_regularize(
        cube = dem_cube,
        res = 240,
        tiles = "18HYE",
        output_dir = output_dir,
        multicores = 2,
        memsize = 4
    )
    s2_reg <- sits_add_base_cube(s2_reg, dem_reg)
}
```
