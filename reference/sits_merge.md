# Merge two data sets (time series or cubes)

To merge two series, we consider that they contain different attributes
but refer to the same data cube and spatiotemporal location. This
function is useful for merging different bands of the same location. For
example, one may want to put the raw and smoothed bands for the same set
of locations in the same tibble.

In the case of data cubes, the function merges the images based on the
following rules:

1.  Only the tiles of both cubes are merged. A tile in one cube only is
    left out with a warning. Cubes with no common tile give an error.

2.  Two images are the same when they have the same file path, without
    the query string. The same band and date with two other files give
    an error.

3.  If the bands are the same, the cube has the dates of both cubes.
    This is useful for merging data from the same sensor on other
    satellites (e.g., Sentinel-2A with Sentinel-2B).

4.  If the bands are not the same and the cubes have common dates, the
    cube has the bands of both cubes on the common dates.

5.  If the bands are not the same, the cubes have no common date and no
    common band, the dates are paired. The step is the smaller median
    distance between dates of the two cubes. Two dates pair when they
    are less than one step apart. The first dates that have no pair are
    left out, and so are the last dates of the longer cube. Any other
    date without a pair gives an error. Each pair takes the earlier
    date. This is useful for merging data from other sensors (e.g.,
    Sentinel-1 with Sentinel-2).

6.  A common band with no common date gives an error.

7.  A DEM cube is copied to every date of the other cube, which must be
    regular. Two DEM cubes give the first one when they have the same
    files, else an error.

8.  Two HLS cubes keep every image of both cubes, also two images of one
    band on one date. They are the only irregular cubes that can be
    merged. Other irregular cubes give an error; use
    [`sits_regularize`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
    first.

The merged cube takes its source, collection and class from the first
cube, or from the cube that is not a DEM. Two HLS cubes give the HLSS30
collection when one of them has it.

## Usage

``` r
sits_merge(data1, data2, ...)

# S3 method for class 'sits'
sits_merge(data1, data2, ..., suffix = c(".1", ".2"))

# S3 method for class 'raster_cube'
sits_merge(data1, data2, ...)

# Default S3 method
sits_merge(data1, data2, ...)
```

## Arguments

- data1:

  Time series (tibble of class "sits") or data cube (tibble of class
  "raster_cube") .

- data2:

  Time series (tibble of class "sits") or data cube (tibble of class
  "raster_cube") .

- ...:

  Additional parameters

- suffix:

  If data1 and data2 are tibble with duplicate bands, this suffix will
  be added (character vector).

## Value

merged data sets (tibble of class "sits" or tibble of class
"raster_cube")

## See also

Other data cube management:
[`sits_add_base_cube()`](https://e-sensing.github.io/sits/reference/sits_add_base_cube.md),
[`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md),
[`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md),
[`sits_cube_replace_path()`](https://e-sensing.github.io/sits/reference/sits_cube_replace_path.md),
[`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md),
[`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md),
[`sits_roi_to_tiles()`](https://e-sensing.github.io/sits/reference/sits_roi_to_tiles.md),
[`sits_tiles_to_roi()`](https://e-sensing.github.io/sits/reference/sits_tiles_to_roi.md)

## Author

Felipe Carvalho, <felipe.carvalho@inpe.br>

Felipe Carlos, <efelipecarlos@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # Retrieve a time series with values of NDVI
    point_ndvi <- sits_select(point_mt_6bands, bands = "NDVI")
    point_evi <- sits_select(point_mt_6bands, bands = "EVI")

    # Merge time series
    point_ndvi_evi <- sits_merge(point_ndvi, point_evi)

    # Plot the two points to see the smoothing effect
    plot(point_ndvi_evi)

    # Two cubes of the same band, one per period
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube_2013 <- sits_cube(
        source = "BDC", collection = "MOD13Q1-6.1",
        data_dir = data_dir, end_date = "2013-12-31"
    )
    cube_2014 <- sits_cube(
        source = "BDC", collection = "MOD13Q1-6.1",
        data_dir = data_dir, start_date = "2014-01-01"
    )
    # Same band, other dates: the result has the dates of both cubes
    cube_ndvi <- sits_merge(cube_2013, cube_2014)
    # A second band on the same dates: the median of each 3 x 3 window
    cube_median <- sits_apply(
        cube_ndvi, NDVI_MEDIAN = w_median(NDVI),
        window_size = 3, output_dir = tempdir()
    )
    cube_median <- sits_select(cube_median, bands = "NDVI_MEDIAN")
    # Same dates, other bands: the result has the bands of both cubes
    cube_both <- sits_merge(cube_ndvi, cube_median)
}
```
