# Plot embeddings predictions

Given a sits tibble of class `"embeddings_predicted"`, plot multi-year
land use/land cover predictions as background temporal intervals and,
optionally, an annual embedding profile.

The x-axis represents time (one record per year). The background
polygons show the predicted class for each annual interval
(`from`–`to`).

When `plot_embedding = "area"`, each yearly embedding vector is shown as
a smoothed vertical area whose width is proportional to the embedding
values along the latent dimensions.

## Usage

``` r
# S3 method for class 'embeddings_predicted'
plot(
  x,
  y,
  ...,
  palette = "Harmonic",
  plot_embedding = c("area", "none"),
  stretch = c(0.02, 0.98),
  class_alpha = 0.7,
  area_alpha = 0.25,
  area_width = 1,
  area_spar = 0.6
)
```

## Arguments

- x:

  Object of class `"embeddings_predicted"`.

- y:

  Ignored.

- ...:

  Further specifications for
  [plot](https://e-sensing.github.io/sits/reference/plot.md).

- palette:

  HCL palette used for visualization in case classes are not in the
  default sits palette.

- plot_embedding:

  Character. Options:

  - `"none"`: plot only the predicted class intervals.

  - `"area"`: overlay a smoothed vertical embedding profile per year.

- stretch:

  Numeric vector of length 2. Lower and upper quantiles used to stretch
  embedding values before plotting (default `c(0.02, 0.98)`). This
  improves robustness to extreme values.

- class_alpha:

  Numeric in `[0, 1]`. Transparency of class polygons (default `0.7`).

- area_alpha:

  Numeric in `[0, 1]`. Transparency of the embedding area (default
  `0.25`).

- area_width:

  Numeric. Horizontal width fraction of the embedding area. Controls how
  far the area extends from each year on the time axis.

- area_spar:

  Numeric. Smoothing parameter passed to
  [`stats::smooth.spline()`](https://rdrr.io/r/stats/smooth.spline.html)
  (default `0.6`). Higher values produce smoother profiles.

## Value

A list of ggplot objects (one per unique location/label), returned
invisibly. The plots are also drawn.

## Details

Embeddings are assumed to be one vector per year. Values are stretched
and rescaled before plotting. The area representation provides a compact
visual summary of the latent trajectory while preserving the temporal
context given by the predicted classes.

## Note

This code is adapted from the dtwSat package by Victor Maus.

## Author

Victor Maus, <vwmaus1@gmail.com>

Gilberto Camara, <gilberto.camara@inpe.br>

Rolf Simoes, <rolf.simoes@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # pre-train an encoder
    encoder <- sits_pre_train(samples_modis_ndvi, sits_ssl_mae())

    # encode the training samples and train a model
    samples_modis_enc <- sits_encode(
        data = sits_sample(samples_modis_ndvi, frac = 0.6),
        encoder = encoder
    )
    ml_model <- sits_train(samples_modis_enc, sits_rfor())

    # encode and classify a point
    point_enc <- sits_encode(
        data = sits_select(point_mt_6bands, bands = "NDVI"),
        encoder = encoder
    )

    point_class <- sits_classify(point_enc, ml_model)

    # only predicted classes
    plot(point_class, plot_embedding = "none")

    # classes + embedding profile
    plot(point_class, plot_embedding = "area")
}
```
