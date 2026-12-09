# Train random forest models

Use Random Forest algorithm to classify samples. This function is a
front-end to the `randomForest` package. Please refer to the
documentation in that package for more details.

## Usage

``` r
sits_rfor(samples = NULL, num_trees = 100L, mtry = NULL, classwt = NULL, ...)
```

## Arguments

- samples:

  Time series with the training samples (tibble of class "sits").

- num_trees:

  Number of trees to grow. This should not be set to too small a number,
  to ensure that every input row gets predicted at least a few times
  (default: 100) (integer, min = 20).

- mtry:

  Number of variables randomly sampled as candidates at each split
  (default: NULL - use default value of
  [`randomForest::randomForest()`](https://rdrr.io/pkg/randomForest/man/randomForest.html)
  function, i.e. `floor(sqrt(features))`).

- classwt:

  Assigns priors to classes, influencing the Gini index for splitting.
  Note that this parameter affects the tree-building process rather than
  just post-hoc voting.

- ...:

  Other parameters to be passed to \`randomForest::randomForest\`
  function.

## Value

Model fitted to input data (to be passed to
[`sits_classify`](https://e-sensing.github.io/sits/reference/sits_classify.md)).

## See also

Other machine learning:
[`sits_formula_linear()`](https://e-sensing.github.io/sits/reference/sits_formula_linear.md),
[`sits_formula_logref()`](https://e-sensing.github.io/sits/reference/sits_formula_logref.md),
[`sits_lightgbm()`](https://e-sensing.github.io/sits/reference/sits_lightgbm.md),
[`sits_lighttae()`](https://e-sensing.github.io/sits/reference/sits_lighttae.md),
[`sits_lstm_fcn()`](https://e-sensing.github.io/sits/reference/sits_lstm_fcn.md),
[`sits_mlp()`](https://e-sensing.github.io/sits/reference/sits_mlp.md),
[`sits_resnet()`](https://e-sensing.github.io/sits/reference/sits_resnet.md),
[`sits_svm()`](https://e-sensing.github.io/sits/reference/sits_svm.md),
[`sits_tae()`](https://e-sensing.github.io/sits/reference/sits_tae.md),
[`sits_tempcnn()`](https://e-sensing.github.io/sits/reference/sits_tempcnn.md),
[`sits_xgboost()`](https://e-sensing.github.io/sits/reference/sits_xgboost.md)

## Author

Alexandre Ywata de Carvalho, <alexandre.ywata@ipea.gov.br>

Rolf Simoes, <rolfsimoes@gmail.com>

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # Example of training a model for time series classification
    # Retrieve the samples for Mato Grosso
    # train a random forest model
    rf_model <- sits_train(samples_modis_ndvi,
        ml_method = sits_rfor
    )
    # classify the point
    point_ndvi <- sits_select(point_mt_6bands, bands = "NDVI")
    # classify the point
    point_class <- sits_classify(
        data = point_ndvi, ml_model = rf_model
    )
    plot(point_class)
}
```
