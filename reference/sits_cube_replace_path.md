# Replace part of the image file paths of a data cube

Rewrites a substring of the image file paths stored in the `file_info`
of a data cube, returning a cube that is still structurally valid. This
is useful when the underlying image files have been moved to a new
location (for example, a different storage root) and the paths recorded
in the cube need to be updated to point to the new location.

Only the requested `file_info` column is changed; every tile row, the
nested `file_info` tables, and the cube's classes are preserved. The
substitution is applied with [`gsub`](https://rdrr.io/r/base/grep.html)
to each path.

## Usage

``` r
sits_cube_replace_path(
  cube,
  pattern,
  replacement,
  column = "path",
  fixed = TRUE
)
```

## Arguments

- cube:

  A data cube (class `"raster_cube"`).

- pattern:

  Character (length 1). Text to look for inside each image path.

- replacement:

  Character (length 1). New text to substitute for `pattern`.

- column:

  Character (length 1). Name of the `file_info` column to edit. Default
  is `"path"`.

- fixed:

  Logical (length 1). If `TRUE` (default), `pattern` is matched
  literally; if `FALSE`, it is treated as a regular expression.

## Value

A data cube (class `"raster_cube"`) with the updated paths.

## Note

This function only rewrites the recorded paths; it does not move or copy
any files. For the resulting cube to be readable, the new paths must
point to files that exist on disk. To copy the images themselves, see
[`sits_cube_copy`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md).

## See also

Other data cube management:
[`sits_add_base_cube()`](https://e-sensing.github.io/sits/reference/sits_add_base_cube.md),
[`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md),
[`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md),
[`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md),
[`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md),
[`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md),
[`sits_roi_to_tiles()`](https://e-sensing.github.io/sits/reference/sits_roi_to_tiles.md),
[`sits_tiles_to_roi()`](https://e-sensing.github.io/sits/reference/sits_tiles_to_roi.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    # rewrite the storage root of every image path
    new_cube <- sits_cube_replace_path(
        cube        = cube,
        pattern     = data_dir,
        replacement = data_dir
    )
}
```
