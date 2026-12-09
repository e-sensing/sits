# Train a Long Short Term Memory Fully Convolutional Network

Uses a branched neural network consisting of a lstm (long short term
memory) branch and a three-layer fully convolutional branch (FCN)
followed by concatenation to classify time series data.

This function is based on the paper by Fazle Karim, Somshubra Majumdar,
and Houshang Darabi. If you use this method, please cite the original
LSTM with FCN paper.

The original python code is available at the website
<https://github.com/titu1994/LSTM-FCN>. This code is licensed as GPL-3.

## Usage

``` r
sits_lstm_fcn(
  samples = NULL,
  samples_validation = NULL,
  cnn_layers = c(64, 64, 64),
  cnn_kernels = c(3, 3, 3),
  cnn_dropout_rates = c(0.3, 0.3, 0.3),
  lstm_width = 8,
  lstm_dropout = 0.8,
  epochs = 150,
  batch_size = 64,
  validation_split = 0.2,
  optimizer = torch::optim_adamw,
  opt_hparams = list(lr = 5e-04, eps = 1e-08, weight_decay = 1e-06),
  lr_decay_epochs = 1,
  lr_decay_rate = 0.95,
  patience = 20,
  min_delta = 0.01,
  seed = NULL,
  verbose = FALSE
)
```

## Arguments

- samples:

  Time series with the training samples.

- samples_validation:

  Time series with the validation samples. if the `samples_validation`
  parameter is provided, the `validation_split` parameter is ignored.

- cnn_layers:

  Number of 1D convolutional filters per layer

- cnn_kernels:

  Size of the 1D convolutional kernels.

- cnn_dropout_rates:

  Dropout rates for the 1D convolutional filters.

- lstm_width:

  Number of neurons in the lstm hidden layer.

- lstm_dropout:

  Dropout rate of the lstm layer.

- epochs:

  Number of iterations to train the model.

- batch_size:

  Number of samples per gradient update.

- validation_split:

  Fraction of training data to be used for validation.

- optimizer:

  Optimizer function to be used.

- opt_hparams:

  Hyperparameters for optimizer: lr : Learning rate of the optimizer
  eps: Term added to the denominator to improve numerical stability.
  weight_decay: L2 regularization

- lr_decay_epochs:

  Number of epochs to reduce learning rate.

- lr_decay_rate:

  Decay factor for reducing learning rate.

- patience:

  Number of epochs without improvements until training stops.

- min_delta:

  Minimum improvement in loss function to reset the patience counter.

- seed:

  Integer seed for the random numbers. The same seed gives the same
  result.

- verbose:

  Verbosity mode (TRUE/FALSE). Default is FALSE.

## Value

A fitted model to be used for classification.

## References

F. Karim, S. Majumdar, H. Darabi and S. Chen, "LSTM Fully Convolutional
Networks for Time Series Classification," in IEEE Access, vol. 6, pp.
1662-1669, 2018,
[doi:10.1109/ACCESS.2017.2779939](https://doi.org/10.1109/ACCESS.2017.2779939)
.

## See also

Other machine learning:
[`sits_formula_linear()`](https://e-sensing.github.io/sits/reference/sits_formula_linear.md),
[`sits_formula_logref()`](https://e-sensing.github.io/sits/reference/sits_formula_logref.md),
[`sits_lightgbm()`](https://e-sensing.github.io/sits/reference/sits_lightgbm.md),
[`sits_lighttae()`](https://e-sensing.github.io/sits/reference/sits_lighttae.md),
[`sits_mlp()`](https://e-sensing.github.io/sits/reference/sits_mlp.md),
[`sits_resnet()`](https://e-sensing.github.io/sits/reference/sits_resnet.md),
[`sits_rfor()`](https://e-sensing.github.io/sits/reference/sits_rfor.md),
[`sits_svm()`](https://e-sensing.github.io/sits/reference/sits_svm.md),
[`sits_tae()`](https://e-sensing.github.io/sits/reference/sits_tae.md),
[`sits_tempcnn()`](https://e-sensing.github.io/sits/reference/sits_tempcnn.md),
[`sits_xgboost()`](https://e-sensing.github.io/sits/reference/sits_xgboost.md)

## Author

Alexandre Assuncao, <alexcarssuncao@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # create an LSTM model
    torch_model <- sits_train(
        samples_modis_ndvi,
        sits_lstm_fcn(epochs = 20, verbose = TRUE)
    )
    # plot the model
    plot(torch_model)
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    # classify a data cube
    probs_cube <- sits_classify(
        data = cube, ml_model = torch_model, output_dir = tempdir()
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
}
```
