# Reclassify a classified cube

Reclassify a classification cube using a set of named expressions.

For cubes of class `"class_cube"`, expressions relabel pixels based on
logical conditions that may combine information from the classified cube
and an optional mask cube.

For `"probs_cube"` and `"probs_vector_cube"`, expressions are used to
group input labels into new labels by aggregating probabilities (summing
probabilities of the selected input labels).

## Usage

``` r
sits_reclassify(cube, ...)

# S3 method for class 'class_cube'
sits_reclassify(
  cube,
  ...,
  mask = NULL,
  rules,
  exclude_mask_na = TRUE,
  resampling = "near",
  memsize = 4L,
  multicores = 2L,
  output_dir,
  version = "v1",
  progress = TRUE
)

# S3 method for class 'probs_cube'
sits_reclassify(
  cube,
  ...,
  rules,
  memsize = 4L,
  multicores = 2L,
  output_dir,
  version = "v1",
  progress = TRUE
)

# Default S3 method
sits_reclassify(cube, ...)
```

## Arguments

- cube:

  Image cube to be reclassified (class `"class_cube"`, `"probs_cube"`,
  or `"probs_vector_cube"`).

- ...:

  Other parameters for specific methods.

- mask:

  Image cube with additional information to be used in expressions
  (class `"class_cube"`). Used only for `"class_cube"` reclassification.

- rules:

  Expressions to be evaluated (named list). For `"class_cube"`,
  expressions must evaluate to logical and may refer to `cube` and
  `mask`. For `"probs_cube"` and `"probs_vector_cube"`, each named rule
  selects one or more input labels (for example using
  `cube %in% c(...)`). The probabilities of the selected labels are
  summed to produce the new label given by the rule name.

- exclude_mask_na:

  Should cube pixels be set to `NA` when `NA` values are found in mask
  pixels? (logical, default TRUE). Used only for `"class_cube"`.

- resampling:

  Method to align `mask` to the grid of `cube`: "near" or "mode"
  (default "near"). Used only for `"class_cube"`.

- memsize:

  Memory available for processing in GB (integer, min = 1, max = 16384).

- multicores:

  Number of cores to be used for processing (integer, min = 1, max =
  2048).

- output_dir:

  Directory where files will be saved (character vector of length 1 with
  valid location).

- version:

  Version of resulting image (character).

- progress:

  Show progress bar? (logical).

## Value

An object of the same type as `cube`: `"class_cube"` for label cubes, or
`"probs_cube"` and `"probs_vector_cube"` for probability cubes and
probability vector cubes, respectively.

## Note

For `"class_cube"`, reclassification changes the class assigned to each
pixel based on user-defined rules. Users should refer to `cube` and
`mask` to construct logical expressions. Expressions are evaluated
sequentially on the original classified values; later rules override
earlier ones.

For `"probs_cube"` and `"probs_vector_cube"`, reclassification is
intended to group classes by combining probabilities. Each named rule
defines a new output label. For each pixel, the probabilities of the
selected input labels are summed and assigned to the corresponding
output label. Rules are evaluated on the original probability layers.

## See also

Other classification:
[`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md),
[`sits_clean()`](https://e-sensing.github.io/sits/reference/sits_clean.md),
[`sits_combine_predictions()`](https://e-sensing.github.io/sits/reference/sits_combine_predictions.md),
[`sits_get_class()`](https://e-sensing.github.io/sits/reference/sits_get_class.md),
[`sits_get_probs()`](https://e-sensing.github.io/sits/reference/sits_get_probs.md),
[`sits_label_classification()`](https://e-sensing.github.io/sits/reference/sits_label_classification.md),
[`sits_show_prediction()`](https://e-sensing.github.io/sits/reference/sits_show_prediction.md),
[`sits_smooth()`](https://e-sensing.github.io/sits/reference/sits_smooth.md),
[`sits_uncertainty()`](https://e-sensing.github.io/sits/reference/sits_uncertainty.md),
[`sits_variance()`](https://e-sensing.github.io/sits/reference/sits_variance.md)

## Author

Rolf Simoes, <rolfsimoes@gmail.com>

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # Example for probs_cube: group labels by summing probabilities

    # Train a model
    rf_model <- sits_train(samples_modis_ndvi, ml_method = sits_rfor)

    # Open a cube
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )

    # Classify cube
    probs_cube <- sits_classify(
        data = cube,
        ml_model = rf_model,
        output_dir = tempdir(),
        version = "classify"
    )

    # Reclassify probs_cube
    probs_nat_veg <- sits_reclassify(
        cube = probs_cube,
        rules = list(
            "Cerrado" = cube %in% c("Cerrado", "Forest")
        ),
        output_dir = tempdir()
    )
    plot(probs_nat_veg)

    # Example for label cube: replacement of labels

    # Open mask map
    data_dir <- system.file("extdata/raster/prodes", package = "sits")
    prodes2021 <- sits_cube(
        source = "USGS",
        collection = "LANDSAT-C2L2-SR",
        data_dir = data_dir,
        parse_info = c(
            "X1", "X2", "tile", "start_date", "end_date",
            "band", "version"
        ),
        bands = "class",
        version = "v20220606",
        labels = c(
            "1" = "Forest", "2" = "Water", "3" = "NonForest",
            "4" = "NonForest2", "6" = "d2007", "7" = "d2008",
            "8" = "d2009", "9" = "d2010", "10" = "d2011",
            "11" = "d2012", "12" = "d2013", "13" = "d2014",
            "14" = "d2015", "15" = "d2016", "16" = "d2017",
            "17" = "d2018", "18" = "r2010", "19" = "r2011",
            "20" = "r2012", "21" = "r2013", "22" = "r2014",
            "23" = "r2015", "24" = "r2016", "25" = "r2017",
            "26" = "r2018", "27" = "d2019", "28" = "r2019",
            "29" = "d2020", "31" = "r2020", "32" = "Clouds2021",
            "33" = "d2021", "34" = "r2021"
        ),
        progress = FALSE
    )
    #' Open classification map
    data_dir <- system.file("extdata/raster/classif", package = "sits")
    ro_class <- sits_cube(
        source = "MPC",
        collection = "SENTINEL-2-L2A",
        data_dir = data_dir,
        parse_info = c(
            "X1", "X2", "tile", "start_date", "end_date",
            "band", "version"
        ),
        bands = "class",
        labels = c(
            "1" = "ClearCut_Fire", "2" = "ClearCut_Soil",
            "3" = "ClearCut_Veg", "4" = "Forest"
        ),
        progress = FALSE
    )
    # Reclassify cube
    ro_mask <- sits_reclassify(
        cube = ro_class,
        mask = prodes2021,
        rules = list(
            "Old_Deforestation" = mask %in% c(
                "d2007", "d2008", "d2009",
                "d2010", "d2011", "d2012",
                "d2013", "d2014", "d2015",
                "d2016", "d2017", "d2018",
                "r2010", "r2011", "r2012",
                "r2013", "r2014", "r2015",
                "r2016", "r2017", "r2018",
                "d2019", "r2019", "d2020",
                "r2020", "r2021"
            ),
            "Water_Mask" = mask == "Water",
            "NonForest_Mask" = mask %in% c("NonForest", "NonForest2")
        ),
        memsize = 4,
        multicores = 2,
        output_dir = tempdir(),
        version = "ex_reclassify"
    )
}
```
