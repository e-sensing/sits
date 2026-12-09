# Obtain predictors for time series samples

Predictors are X-Y values required for machine learning algorithms,
organized as a data table where each row corresponds to a training
sample. The first two columns of the predictors table are categorical
(`label_id` and `label`). The other columns are the values of each band
and time, organized first by band and then by time.

## Usage

``` r
sits_predictors(samples)
```

## Arguments

- samples:

  Time series in sits format (tibble of class "sits")

## Value

The predictors for the sample: a data.frame with one row per sample.

## See also

Other predictor helpers:
[`sits_pred_features()`](https://e-sensing.github.io/sits/reference/sits_pred_features.md),
[`sits_pred_normalize()`](https://e-sensing.github.io/sits/reference/sits_pred_normalize.md),
[`sits_pred_references()`](https://e-sensing.github.io/sits/reference/sits_pred_references.md),
[`sits_pred_sample()`](https://e-sensing.github.io/sits/reference/sits_pred_sample.md),
[`sits_stats()`](https://e-sensing.github.io/sits/reference/sits_stats.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # Include a new machine learning function (naive bayes)

    sits_naive_bayes <- function(samples = NULL){
        train_fun <- function(samples) {
            # Data normalization
            ml_stats <- sits_stats(samples)
            train_samples <- sits_predictors(samples)
            train_samples <- sits_pred_normalize(
                pred = train_samples,
                stats = ml_stats
            )
            # call method and return the trained model
            nb_model <- e1071::naiveBayes(
                x = sits_pred_features(train_samples),
                y = as.factor(sits_pred_references(train_samples))
            )

            # construct model predict closure function and returns
            predict_fun <- function(values) {
                # retrieve the prediction (values and probs)
                prediction <- tibble::as_tibble(
                    stats::predict(nb_model,
                        newdata = values,
                        type = "raw"
                    )
                )
                return(prediction)
            }
            class(predict_fun) <- c("sits_model", "naiveBayes", class(predict_fun))
            return(predict_fun)
        }
        result <- sits_factory_function(samples, train_fun)
        return(result)
    }
    # create an naiveBayes model using a set of samples
    nb_model <- sits_train(samples_modis_ndvi, sits_naive_bayes)
    # classify a point
    point_ndvi <- sits_select(point_mt_6bands, bands = "NDVI")
    point_class <- sits_classify(point_ndvi, nb_model, multicores = 1)
    plot(point_class)
}
```
