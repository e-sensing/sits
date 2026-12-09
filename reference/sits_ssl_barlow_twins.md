# Self-supervised Barlow Twins pre-training with resampling augmentation

Self-supervised pre-training using the Barlow Twins loss and a torch
encoder. Two views of each sample are created on-the-fly using the
resampling augmentation of Saget et al. (2025): the time series is
upsampled, two disjoint subsequences are drawn with a temporal coverage
constraint, and each is resampled back to the original length. No labels
are required.

Both views are passed through a shared encoder and projector. The Barlow
Twins loss makes the cross-correlation matrix of the two views'
embeddings close to the identity: the diagonal -\> 1 (invariance) and
the off-diagonal -\> 0 (redundancy reduction). No negatives are
required.

Unlike the supervised
[`sits_barlow_twins`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md)
(which pairs two different samples that share a class label), this
function is fully self-supervised: the two views come from the same
sample via augmentation, so no labels are used during pre-training.

The function can be used in two ways:

- If `samples` is provided, it trains immediately and returns an
  encoder-ready model object (see Value).

- If `samples = NULL`, it returns a training function with signature
  `function(samples)` that can be passed to
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  or called later.

## Usage

``` r
sits_ssl_barlow_twins(
  samples = NULL,
  embedding_dim = 64L,
  proj_dim = 128L,
  bt_lambda = 0.005,
  encoder_model = sits_tempcnn(),
  epochs = 150L,
  batch_size = 128L,
  validation_split = 0.2,
  optimizer = torch::optim_adamw,
  opt_hparams = list(lr = 5e-04, eps = 1e-08, weight_decay = 1e-06),
  lr_decay_epochs = 1L,
  lr_decay_rate = 0.95,
  patience = 20L,
  min_delta = 0.01,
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

  Integer. Dimensionality of the encoder embedding (exported features).
  Default: 64L.

- proj_dim:

  Integer. Dimensionality of the projector head used only during
  pre-training. Default: 128L.

- bt_lambda:

  Numeric. Weight of the redundancy-reduction (off-diagonal) term in the
  Barlow Twins loss. Default: 5e-3.

- encoder_model:

  Function. Deep learning method that takes time series as input and
  produces latent representations that are used to compute the loss
  function (suggested options:
  [`sits_tempcnn()`](https://e-sensing.github.io/sits/reference/sits_tempcnn.md),
  [`sits_lighttae()`](https://e-sensing.github.io/sits/reference/sits_lighttae.md),
  [`sits_resnet()`](https://e-sensing.github.io/sits/reference/sits_resnet.md)).
  Default:
  [`sits_tempcnn()`](https://e-sensing.github.io/sits/reference/sits_tempcnn.md).

- epochs:

  Integer. Maximum number of training epochs.

- batch_size:

  Integer. Batch size for training. Larger values improve the Barlow
  Twins cross-correlation estimate. Default: 128L.

- validation_split:

  Numeric in (0, 1). Fraction of samples held out for validation loss
  monitoring.

- optimizer:

  Function. A `torch` optimizer constructor (default:
  [`torch::optim_adamw`](https://torch.mlverse.org/docs/reference/optim_adamw.html)).

- opt_hparams:

  Named list of optimizer hyperparameters. Common entries: `lr`, `eps`,
  `weight_decay`.

- lr_decay_epochs:

  Integer. Step size (in epochs) for LR decay.

- lr_decay_rate:

  Numeric. Multiplicative LR decay factor.

- patience:

  Integer. Early-stopping patience (epochs without improvement).

- min_delta:

  Numeric. Minimum improvement required to reset the patience counter.

- verbose:

  Logical. Print training progress?

- seed:

  Integer seed for the random numbers. The same seed gives the same
  result.

## Value

If `samples = NULL`, a training function with signature
`function(samples)` that trains a Barlow Twins model and returns a
pretrained encoder (a `sits_encoder` closure).

If `samples` is provided, the result of applying the training function
to `samples` directly.

## Details

The augmentation strategy creates two views of each sample using the
resampling method of Saget et al. (2025). The original time series
(length `T`) is upsampled to `2T` timesteps by linear interpolation. Two
disjoint subsequences of `T/2` timesteps are drawn from the upsampled
series, with a constraint that at least `floor((T/2)/4)` timesteps fall
in each temporal quarter. Each subsequence is then resampled back to `T`
positions by rescaling its timestamps and interpolating, producing two
views that preserve overall temporal structure while differing in
fine-grained detail. Because the subsampling is random, views differ at
every epoch.

## References

Zbontar, J., Jing, L., Misra, I., LeCun, Y., & Deny, S. (2021). *Barlow
Twins: Self-Supervised Learning via Redundancy Reduction*. Proceedings
of the 38th International Conference on Machine Learning (ICML).

Saget, A., Lafabregue, B., Cornuéjols, A., & Gançarski, P. (2025).
*Resampling Augmentation for Time Series Contrastive Learning:
Application to Remote Sensing*. arXiv:2506.18587.

## See also

Other self-supervised learning and embeddings:
[`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md),
[`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md),
[`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md),
[`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md),
[`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md),
[`sits_ssl_mae()`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md),
[`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    model <- sits_pre_train(
        samples_modis_ndvi,
        sits_ssl_barlow_twins(
            embedding_dim = 32L,
            epochs        = 20L
        )
    )
}
```
