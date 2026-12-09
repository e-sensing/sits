# Convert tile information to ROI in WGS84

Takes a list of tiles from a given grid system and produces a ROI
(region of interest) in WGS84 covering them.

## Usage

``` r
sits_tiles_to_roi(tiles, grid_system = "MGRS")
```

## Arguments

- tiles:

  Character vector with names of tiles from the selected `grid_system`.

- grid_system:

  Grid system that the `tiles` belong to. Currently supported grid
  systems are the MGRS grid (`"MGRS"`, default) and those used by the
  Brazil Data Cube (`"BDC_LG_V2"`, `"BDC_MD_V2"` and `"BDC_SM_V2"`).

## Value

roi Valid ROI to use in other SITS functions

## See also

Other data cube management:
[`sits_add_base_cube()`](https://e-sensing.github.io/sits/reference/sits_add_base_cube.md),
[`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md),
[`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md),
[`sits_cube_replace_path()`](https://e-sensing.github.io/sits/reference/sits_cube_replace_path.md),
[`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md),
[`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md),
[`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md),
[`sits_roi_to_tiles()`](https://e-sensing.github.io/sits/reference/sits_roi_to_tiles.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

Rolf Simoes, <rolf.simoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
# Convert MGRS tiles to a ROI
roi <- sits_tiles_to_roi(c("22KGA", "22KGV"))

# Convert Brazil Data Cube (large grid) tiles to a ROI
roi <- sits_tiles_to_roi(
  c("003004", "003005"), grid_system = "BDC_LG_V2"
)
}
```
