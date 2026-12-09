# Pre-train a Masked Autoencoder for self-supervised learning of time series

`sits_ssl_mae()` Implements a masked autoencoder (MAE) algorithm. It
performs self-supervised learning by masking a subset of timesteps in
each sample time series, training an encoder-decoder model to
reconstruct the original signal, and returning the pretrained encoder as
a `torch` module.

The function can be used in two ways:

- If `samples` is provided, it trains immediately and returns an
  encoder-ready model object (see Value).

- If `samples = NULL`, it returns a training function with signature
  `function(samples)` that can be passed to
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  or called later.

## Usage

``` r
sits_ssl_mae(
  samples = NULL,
  embedding_dim = 64L,
  masking_method = "random",
  mask_ratio = 0.6,
  mask_value = 0,
  masked_bands = NULL,
  encoder_model = sits_tempcnn(),
  decoder_width = 128L,
  dropout_rate = 0.2,
  epochs = 150L,
  batch_size = 128L,
  validation_split = 0.2,
  optimizer = torch::optim_adamw,
  opt_hparams = list(lr = 5e-04, eps = 1e-08, weight_decay = 1e-06),
  lr_decay_epochs = 1,
  lr_decay_rate = 0.95,
  patience = 20,
  min_delta = 0.005,
  verbose = FALSE,
  seed = NULL
)
```

## Arguments

- samples:

  A `sits` samples object. If `NULL` (default), returns a training
  function. If provided, triggers immediate training. Base data samples
  (e.g., `sits_base`) are not supported.

- embedding_dim:

  Integer. Dimensionality of the latent embedding produced by the
  encoder (Default: 64L).

- masking_method:

  Character. Mask selection strategy. Options are `"random"` or
  `"contiguous"`.

- mask_ratio:

  Numeric in (0, 1). Fraction of timesteps to mask.

- mask_value:

  Numeric. Fill value used for masked timesteps.

- masked_bands:

  Character vector specifying which bands to mask. If `NULL`, all bands
  are eligible for masking.

- encoder_model:

  Function. Deep learning method that takes time series as input and
  produces latent representations that are used to compute the loss
  function (suggested options:
  [`sits_tempcnn()`](https://e-sensing.github.io/sits/reference/sits_tempcnn.md),
  [`sits_lighttae()`](https://e-sensing.github.io/sits/reference/sits_lighttae.md),
  [`sits_resnet()`](https://e-sensing.github.io/sits/reference/sits_resnet.md)).
  Default:
  [`sits_tempcnn()`](https://e-sensing.github.io/sits/reference/sits_tempcnn.md).

- decoder_width:

  Integer. Width of the decoder MLP hidden layer.

- dropout_rate:

  Dropout rates (0,1) for the linear module of the decoder.

- epochs:

  Integer. Maximum number of training epochs.

- batch_size:

  Integer. Batch size used for training and validation.

- validation_split:

  Numeric in (0, 1). Fraction of samples held out for validation loss
  monitoring.

- optimizer:

  Function. A `torch` optimizer constructor, such as
  [`torch::optim_adamw`](https://torch.mlverse.org/docs/reference/optim_adamw.html).

- opt_hparams:

  List of optimizer hyperparameters passed to `optimizer`. Common
  entries include `lr`, `eps`, and `weight_decay`. Only parameters
  supported by the chosen optimizer are accepted.

- lr_decay_epochs:

  Integer. Step size (in epochs) for learning-rate decay when using the
  step scheduler.

- lr_decay_rate:

  Numeric. Multiplicative decay factor applied by the learning-rate
  scheduler.

- patience:

  Integer. Number of epochs without improvement in validation loss
  before early stopping.

- min_delta:

  Numeric. Minimum decrease in validation loss required to reset the
  early-stopping patience counter.

- verbose:

  Logical. If `TRUE`, prints training progress and per-epoch losses.

- seed:

  Integer seed for the random numbers. The same seed gives the same
  result.

## Value

If `samples = NULL`, returns a training function with signature
`function(samples)` that trains an MAE and returns a pretrained encoder
(a `torch` module).

If `samples` is provided, returns the result of applying the training
function to `samples` (i.e., a pretrained encoder-ready model object
used by the `sits` pretraining pipeline).

## Details

During training, the procedure:

1.  Masks each sample time series according to `masking_method`,
    `mask_ratio`, `mask_value`, and `masked_bands`.

2.  Normalizes inputs and targets using quantile-based statistics
    derived from the original samples.

3.  Splits data into training and validation partitions according to
    `validation_split`.

4.  Trains an encoder-decoder model with a masked MSE objective, where
    loss is computed only over masked positions.

5.  Applies early stopping and step learning-rate scheduling.

6.  Discards the decoder after training, returning the pretrained
    encoder for use in downstream tasks.

The decoder used during pretraining is a multilayer perceptron (MLP)
specifically designed for MAE reconstruction. This decoder maps latent
embeddings back to full time-series representations before being
discarded after pretraining.

Note: unlike the original vision MAE (He et al., 2022), where the
encoder processes only visible (unmasked) patches, this implementation
feeds the full time series to the encoder with masked positions replaced
by `mask_value`. This simplification is standard for temporal data and
functions as a denoising autoencoder variant of the MAE objective.

When GPU execution is enabled in the environment, training may run on
GPU via luz accelerators. Otherwise, it runs on CPU.

## References

He, K., Chen, X., Xie, S., Li, Y., Dollár, P., & Girshick, R. (2022).
*Masked Autoencoders Are Scalable Vision Learners*. Proceedings of the
IEEE/CVF Conference on Computer Vision and Pattern Recognition (CVPR).

## See also

Other self-supervised learning and embeddings:
[`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md),
[`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md),
[`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md),
[`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md),
[`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md),
[`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md),
[`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)

## Author

Alexandre Assuncao <alexcarssuncao@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    model <- sits_pre_train(
        samples_modis_ndvi,
        sits_ssl_mae(
            embedding_dim = 32L,
            epochs        = 20L
        )
    )
}
```
