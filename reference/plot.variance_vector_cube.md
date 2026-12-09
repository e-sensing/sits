# Plot variance vector cubes

Plots a variance vector cube, which result from running a variance
estimator on a probability vector cube.

## Usage

``` r
# S3 method for class 'variance_vector_cube'
plot(
  x,
  ...,
  tile = x[["tile"]][[1L]],
  roi = NULL,
  palette = "YlGnBu",
  rev = FALSE,
  quantile = 0.75,
  scale = 1,
  max_cog_size = 1024L,
  seg_color = "black",
  line_width = 0.5,
  legend_position = "inside",
  legend_title = "logvar"
)
```

## Arguments

- x:

  Object of class "variance_vector_cube".

- ...:

  Further specifications for
  [plot](https://e-sensing.github.io/sits/reference/plot.md).

- tile:

  Tile to be plotted.

- roi:

  Region of interest (see notes below).

- palette:

  RColorBrewer or "cols4all" palette

- rev:

  Reverse order of colors in palette?

- quantile:

  Upper quantile threshold to plot (default = 0.75)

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

  Title of legend (default = "logvar")

## Value

A plot containing local variance with segment overlay.

## Author

Gilberto Camara, <gilberto.camara@inpe.br>
