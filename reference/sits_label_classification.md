# Build a labelled image from a probability cube

Takes a set of classified raster layers with probabilities, and labels
them based on the maximum probability for each pixel. This function is
the final step of the main land classification workflow.

When the input is a `probs_vector_cube` (produced by
[`sits_classify`](https://e-sensing.github.io/sits/reference/sits_classify.md)
from a segmented cube), this function performs segment-based labeling:
pixel-level probabilities are aggregated inside each segment using the
method specified by `label_method`. All pixels within a segment receive
the same class label in the output raster. A GPKG file with segment
summaries (including a `class` column) is written automatically.

## Usage

``` r
sits_label_classification(cube, ...)

# S3 method for class 'probs_cube'
sits_label_classification(
  cube,
  ...,
  memsize = 4L,
  multicores = 2L,
  output_dir,
  version = "v1",
  progress = TRUE
)

# S3 method for class 'probs_vector_cube'
sits_label_classification(
  cube,
  ...,
  label_method = "mean",
  memsize = 4L,
  multicores = 2L,
  output_dir,
  version = "v1",
  progress = TRUE
)

# S3 method for class 'raster_cube'
sits_label_classification(cube, ...)

# S3 method for class 'derived_cube'
sits_label_classification(cube, ...)

# Default S3 method
sits_label_classification(cube, ...)
```

## Arguments

- cube:

  Classified image data cube (`probs_cube` or `probs_vector_cube`).

- ...:

  Configuration parameters for
  [`exactextractr::exact_extract`](https://isciences.gitlab.io/exactextractr/reference/exact_extract.html)

- memsize:

  maximum overall memory (in GB) to label the classification.

- multicores:

  Number of workers to label the classification in parallel.

- output_dir:

  Output directory for classified files.

- version:

  Version of resulting image (in the case of multiple runs).

- progress:

  Show progress bar?

- label_method:

  Decision method for segment-based labeling. One of "mean" (default),
  "median", or "majority". Only used when input is a probs_vector_cube.

## Value

A data cube with an image with the classified map. When input is a
`probs_vector_cube`, the output is a `class_vector_cube` with
`vector_info` preserved.

## Note

The main `sits` classification workflow has the following steps:

1.  [`sits_cube`](https://e-sensing.github.io/sits/reference/sits_cube.md):
    selects a ARD image collection from a cloud provider.

2.  [`sits_cube_copy`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md):
    copies an ARD image collection from a cloud provider to a local
    directory for faster processing.

3.  [`sits_regularize`](https://e-sensing.github.io/sits/reference/sits_regularize.md):
    create a regular data cube from an ARD image collection.

4.  [`sits_apply`](https://e-sensing.github.io/sits/reference/sits_apply.md):
    create new indices by combining bands of a regular data cube
    (optional).

5.  [`sits_get_data`](https://e-sensing.github.io/sits/reference/sits_get_data.md):
    extract time series from a regular data cube based on user-provided
    labelled samples.

6.  [`sits_train`](https://e-sensing.github.io/sits/reference/sits_train.md):
    train a machine learning model based on image time series.

7.  [`sits_classify`](https://e-sensing.github.io/sits/reference/sits_classify.md):
    classify a data cube using a machine learning model and obtain a
    probability cube.

8.  [`sits_smooth`](https://e-sensing.github.io/sits/reference/sits_smooth.md):
    post-process a probability cube using a spatial smoother to remove
    outliers and increase spatial consistency.

9.  `sits_label_classification`: produce a classified map by selecting
    the label with the highest probability from a smoothed cube.

The OBIA workflow adds segmentation before classification:

1.  [`sits_segment`](https://e-sensing.github.io/sits/reference/sits_segment.md):
    segment the raster cube to produce a vector_cube.

2.  [`sits_classify`](https://e-sensing.github.io/sits/reference/sits_classify.md):
    classify pixel-level probabilities, preserving vector support.

3.  `sits_label_classification`: aggregate probabilities per segment and
    assign class labels.

Please refer to the sits documentation available in
<https://e-sensing.github.io/sitsbook/> for detailed examples.

## See also

Other classification:
[`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md),
[`sits_clean()`](https://e-sensing.github.io/sits/reference/sits_clean.md),
[`sits_combine_predictions()`](https://e-sensing.github.io/sits/reference/sits_combine_predictions.md),
[`sits_get_class()`](https://e-sensing.github.io/sits/reference/sits_get_class.md),
[`sits_get_probs()`](https://e-sensing.github.io/sits/reference/sits_get_probs.md),
[`sits_reclassify()`](https://e-sensing.github.io/sits/reference/sits_reclassify.md),
[`sits_show_prediction()`](https://e-sensing.github.io/sits/reference/sits_show_prediction.md),
[`sits_smooth()`](https://e-sensing.github.io/sits/reference/sits_smooth.md),
[`sits_uncertainty()`](https://e-sensing.github.io/sits/reference/sits_uncertainty.md),
[`sits_variance()`](https://e-sensing.github.io/sits/reference/sits_variance.md)

## Author

Rolf Simoes, <rolfsimoes@gmail.com>

Felipe Souza, <felipe.souza@inpe.br>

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
    # classify a data cube
    probs_cube <- sits_classify(
        data = cube, ml_model = rfor_model, output_dir = tempdir()
    )
    # plot the probability cube
    plot(probs_cube)
    # smooth the probability cube using Bayesian statistics
    bayes_cube <- sits_smooth(probs_cube, output_dir = tempdir())
    # plot the smoothed cube
    plot(bayes_cube)
    # label the probability cube
    label_cube <- sits_label_classification(
        bayes_cube,
        output_dir = tempdir()
    )
    # plot the labelled cube
    plot(label_cube)

    # segment the cube and classify the segments
    segments <- sits_segment(
        cube = cube,
        seg_fn = sits_snic(
            grid_seeding = "diamond",
            spacing = 15,
            compactness = 0.5,
            padding = 2
        ),
        output_dir = tempdir()
    )
    seg_probs <- sits_classify(
        data = segments,
        ml_model = rfor_model,
        output_dir = tempdir()
    )
    # label each segment by the mean of its pixel probabilities
    seg_label <- sits_label_classification(
        cube = seg_probs,
        label_method = "mean",
        output_dir = tempdir()
    )
    plot(seg_label)
}
```
