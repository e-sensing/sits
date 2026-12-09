# Supervised contrastive learning for time series

Supervised contrastive (SupCon) pre-training of `sits` encoders, based
on the loss proposed by Khosla et al. (2020). The method learns an
embedding space in which time-series samples sharing the same label are
pulled together while samples with different labels are pushed apart.

For each batch, two views per sample are created by pairing every anchor
with a same-class sample. Both views are passed through a shared encoder
and projection head and are L2-normalized. The resulting `2B` embeddings
are pooled and each embedding is contrasted against every other
embedding (excluding itself) using temperature-scaled cosine similarity,
with positives defined by matching labels.

After pre-training, the projection head is discarded and only the
encoder is kept for downstream use via
[`sits_encode`](https://e-sensing.github.io/sits/reference/sits_encode.md).

The function can be used in two ways:

- If `samples` is provided, it trains immediately and returns an
  encoder-ready model object (see Value).

- If `samples = NULL`, it returns a training function with signature
  `function(samples)` that can be passed to
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  or called later.

## Usage

``` r
sits_contrastive_learning(
  samples = NULL,
  embedding_dim = 64L,
  proj_dim = 128L,
  scaling = 0.07,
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

  Integer. Dimensionality of the projection head output used only during
  pre-training (discarded afterwards). Default: 128L.

- scaling:

  Numeric. Scaling for the contrastive loss. Lower values sharpen the
  similarity distribution. Default: 0.07.

- num_pairs:

  Integer or `NULL`. Total number of pairs to form. When `NULL`
  (default), one pair is formed per sample.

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

  Integer. Batch size for training. Larger batches provide more
  positives/negatives per sample. Default: 128L.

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
`function(samples)` that trains a supervised contrastive model and
returns a pretrained encoder (a `sits_encoder` closure).

If `samples` is provided, the result of applying the training function
to `samples` directly.

## Details

The supervised contrastive (SupCon) loss generalizes the InfoNCE/NT-Xent
objective by allowing multiple positives per anchor. For each of the
`2B` L2-normalized embeddings in a batch, all other embeddings that
share the anchor's label act as positives and the remaining embeddings
act as negatives. Pairwise cosine similarities are divided by the
temperature `scaling` and combined in a log-softmax form; the loss is
averaged over the positives of each anchor and then over the batch.

The `scaling` parameter (temperature) controls the sharpness of the
similarity distribution. Lower temperatures sharpen it and place more
weight on the hardest negatives, encouraging stronger separation at the
cost of noisier gradients; higher temperatures soften it. The default of
`0.07` follows Khosla et al. (2020). Larger batches also help, since
they expose more positives and negatives per anchor and yield a stronger
contrastive signal.

## References

Khosla, P., Teterwak, P., Wang, C., et al. (2020). *Supervised
Contrastive Learning*. arXiv:2004.11362.

## See also

Other self-supervised learning and embeddings:
[`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md),
[`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md),
[`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md),
[`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md),
[`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md),
[`sits_ssl_mae()`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md),
[`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)

## Author

Alexandre Assuncao, <alexcarssuncao@gmail.com>

Gilberto Camara, <gilberto.camara@inpe.br>

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    model <- sits_pre_train(
        samples_modis_ndvi,
        sits_contrastive_learning(
            embedding_dim  = 32L,
            epochs         = 20L
        )
    )
}
```
