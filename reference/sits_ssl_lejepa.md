# Self-supervised LeJEPA pre-training with resampling augmentation

Self-supervised pre-training using the LeJEPA (Lean Joint-Embedding
Predictive Architecture) loss and a torch encoder. Two views of each
sample are created on-the-fly using the resampling augmentation of Saget
et al. (2025). No labels are required.

The LeJEPA loss combines two terms:

1.  **Invariance**: MSE between each view's projected embedding and the
    mean across views — pulls views together.

2.  **SIGReg** (Sketched Isotropic Gaussian Regularization): constrains
    embeddings to an isotropic Gaussian distribution by comparing 1-D
    projections to the Gaussian characteristic function — prevents
    representational collapse without teacher-student networks or
    stop-gradients.

These two terms are balanced by a single hyperparameter `lambda`.

The function can be used in two ways:

- If `samples` is provided, it trains immediately and returns an
  encoder-ready model object (see Value).

- If `samples = NULL`, it returns a training function with signature
  `function(samples)` that can be passed to
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  or called later.

## Usage

``` r
sits_ssl_lejepa(
  samples = NULL,
  embedding_dim = 64L,
  proj_dim = 128L,
  lj_lambda = 0.02,
  num_knots = 17L,
  num_slices = 256L,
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
  function. If provided, triggers immediate training.

- embedding_dim:

  Integer. Dimensionality of the encoder embedding. Default: 64L.

- proj_dim:

  Integer. Dimensionality of the projector head used only during
  pre-training. Default: 128L.

- lj_lambda:

  Numeric in (0, 1). Trade-off between invariance (`1 - lj_lambda`) and
  SIGReg (`lj_lambda`). Default: 0.02.

- num_knots:

  Integer. Number of quadrature knots for the SIGReg characteristic
  function test. Default: 17L.

- num_slices:

  Integer. Number of random projection directions for SIGReg. Default:
  256L.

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

  Integer. Batch size for training. Default: 512L.

- validation_split:

  Numeric in (0, 1). Fraction of samples held out for validation loss
  monitoring.

- optimizer:

  Function. A `torch` optimizer constructor (default:
  [`torch::optim_adamw`](https://torch.mlverse.org/docs/reference/optim_adamw.html)).

- opt_hparams:

  Named list of optimizer hyperparameters.

- lr_decay_epochs:

  Integer. Step size (in epochs) for LR decay.

- lr_decay_rate:

  Numeric. Multiplicative LR decay factor.

- patience:

  Integer. Early-stopping patience.

- min_delta:

  Numeric. Minimum improvement for early stopping.

- verbose:

  Logical. Print training progress?

- seed:

  Integer seed for the random numbers. The same seed gives the same
  result.

## Value

If `samples = NULL`, a training function. If `samples` is provided, a
pretrained encoder closure (class `sits_encoder`).

## Details

The augmentation strategy uses the resampling method of Saget et al.
(2025): the time series is upsampled, two disjoint subsequences are
drawn with a temporal coverage constraint, and each is resampled back to
the original length.

Unlike VICReg (which uses three separate regularization terms), LeJEPA
replaces all collapse-prevention heuristics with the single SIGReg
objective, yielding a simpler and more theoretically grounded method
with a single trade-off hyperparameter.

## References

Balestriero, R. & LeCun, Y. (2025). *LeJEPA: Provable and Scalable
Self-Supervised Learning Without the Heuristics*. arXiv:2511.08544.

Saget, A., Lafabregue, B., Cornuéjols, A., & Gançarski, P. (2025).
*Resampling Augmentation for Time Series Contrastive Learning:
Application to Remote Sensing*. arXiv:2506.18587.

## See also

Other self-supervised learning and embeddings:
[`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md),
[`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md),
[`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md),
[`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md),
[`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md),
[`sits_ssl_mae()`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md),
[`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    model <- sits_pre_train(
        samples_modis_ndvi,
        sits_ssl_lejepa(
            embedding_dim = 32L,
            epochs        = 20L
        )
    )
}
```
