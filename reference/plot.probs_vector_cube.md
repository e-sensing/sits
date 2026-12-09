# Plot probability vector cubes

Plots a probability vector cube, which result from first running a
segmentation
[`sits_segment`](https://e-sensing.github.io/sits/reference/sits_segment.md)
and then running a machine learning classification model. The result is
a probability raster overlaid with segment vector boundaries.

## Usage

``` r
# S3 method for class 'probs_vector_cube'
plot(
  x,
  ...,
  tile = x[["tile"]][[1L]],
  roi = NULL,
  labels = NULL,
  palette = "YlGn",
  rev = FALSE,
  quantile = NULL,
  scale = 1,
  max_cog_size = 512L,
  seg_color = "black",
  line_width = 0.5,
  legend_position = "outside",
  legend_title = "probs"
)
```

## Arguments

- x:

  Object of class "probs_vector_cube".

- ...:

  Further specifications for
  [plot](https://e-sensing.github.io/sits/reference/plot.md).

- tile:

  Tile to be plotted.

- roi:

  Region of interest (see notes below).

- labels:

  Labels to plot

- palette:

  RColorBrewer or "cols4all" palette

- rev:

  Reverse order of colors in palette?

- quantile:

  Minimum quantile to plot

- scale:

  Scale to plot map (0.4 to 1.0)

- max_cog_size:

  Maximum size of COG overviews (lines or columns)

- seg_color:

  Color for segment borders (default = "black")

- line_width:

  Line width for segment borders (default = 0.5)

- legend_position:

  Where to place the legend (default = "outside")

- legend_title:

  Title of legend (default = "probs")

## Value

A plot containing probabilities associated to each class with segment
overlay.

## Note

To see which color palettes are supported, please run
cols4all::c4a_gui(). To define a `roi` use one of:

- A path to a shapefile with polygons;

- A path to a single-layer geopackage file ("gpkg") with polygons;

- A `sfc` or `sf` object from `sf` package;

- A `SpatExtent` object from `terra` package;

- A named `vector` (`"lon_min"`, `"lat_min"`, `"lon_max"`, `"lat_max"`)
  in WGS84;

- A named `vector` (`"xmin"`, `"xmax"`, `"ymin"`, `"ymax"`) with XY
  coordinates.

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # create a random forest model
    rfor_model <- sits_train(samples_modis_ndvi, sits_rfor())
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    # segment the image
    segments <- sits_segment(
        cube = cube,
        seg_fn = sits_snic(
            grid_seeding = "diamond",
            spacing = 7,
            compactness = 0.5,
            padding = 0
        ),
        output_dir = tempdir()
    )
    # classify a data cube
    probs_vector_cube <- sits_classify(
        data = segments,
        ml_model = rfor_model,
        output_dir = tempdir()
    )
    # plot the resulting probability cube with segment overlay
    plot(probs_vector_cube)
}
```
