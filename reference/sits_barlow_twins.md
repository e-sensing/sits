# Barlow Twins encoder for image time series

Supervised pre-training using the Barlow Twins loss and a torch encoder.
Two time series with the same class label are passed through a shared
encoder + projector. The Barlow Twins loss makes the cross-correlation
matrix of the two views' embeddings close to the identity: the diagonal
-\> 1 (invariance) and the off-diagonal -\> 0 (redundancy reduction). No
negatives are required.

The function can be used in two ways:

- If `samples` is provided, it trains immediately and returns an
  encoder-ready model object (see Value).

- If `samples = NULL`, it returns a training function with signature
  `function(samples)` that can be passed to
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  or called later.

## Usage

``` r
sits_barlow_twins(
  samples = NULL,
  embedding_dim = 64L,
  proj_dim = 256L,
  bt_lambda = 0.005,
  num_pairs = NULL,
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
  pre-training. Default: 256L.

- bt_lambda:

  Numeric. Weight of the redundancy-reduction (off-diagonal) term in the
  Barlow Twins loss. Default: 5e-3.

- num_pairs:

  Integer or `NULL`. Total number of pairs to form per epoch. When
  `NULL` (default), one pair is formed for every sample in the training
  split.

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

  Integer seed for the random numbers. Can also be set externally by
  set.seed()

## Value

If `samples = NULL`, a training function with signature
`function(samples)` that trains a Barlow Twins model and returns a
pretrained encoder (a `sits_encoder` closure).

If `samples` is provided, the result of applying the training function
to `samples` directly.

## References

Zbontar, J., Jing, L., Misra, I., LeCun, Y., & Deny, S. (2021). *Barlow
Twins: Self-Supervised Learning via Redundancy Reduction*. Proceedings
of the 38th International Conference on Machine Learning (ICML).

## See also

Other self-supervised learning and embeddings:
[`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md),
[`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md),
[`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md),
[`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md),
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
        sits_barlow_twins(
            embedding_dim  = 32L,
            epochs         = 20L
        )
    )
}
```
