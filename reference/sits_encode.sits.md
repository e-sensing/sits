# Encode a set of time series

Encodes a sits time-series tibble using a pre-trained deep learning
encoder returned by
[`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md).

This method is dispatched when `data` is a tibble of class `"sits"`. The
output preserves the input structure and replaces the `time_series`
column with the corresponding embeddings.

## Usage

``` r
# S3 method for class 'sits'
sits_encode(
  data,
  encoder,
  ...,
  impute_fn = impute_linear(),
  multicores = 2L,
  threads = NULL,
  gpu_memory = 4L,
  batch_size = 2L^gpu_memory,
  progress = TRUE
)
```

## Arguments

- data:

  Set of time series (tibble of class `"sits"`).

- encoder:

  Encoder closure trained by
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  (class `"sits_encoder"`).

- ...:

  Additional arguments passed to lower-level encoding routines.

- impute_fn:

  Imputation function used to interpolate missing values in each time
  series (default:
  [`impute_linear`](https://e-sensing.github.io/sits/reference/impute_linear.md)).

- multicores:

  Integer. Number of CPU cores used for processing (minimum 1, maximum
  2048).

- threads:

  Integer, or NULL. Number of torch threads in this process (NULL uses
  the available CPUs). Ignored when torch has no OpenMP (macOS).

- gpu_memory:

  Numeric. GPU memory available for encoding (in GB).

- batch_size:

  Integer. Batch size used when encoding on GPU.

- progress:

  Logical. If `TRUE`, show a progress bar.

## Value

A tibble of class `"sits"` with `time_series` containing the embeddings
produced by `encoder`.

## Note

The `impute_fn` parameter defines a one-dimensional imputation function
used to interpolate missing values. Users may provide custom functions
that follow the same contract.

The encoding backend is selected automatically. When GPU execution is
available and the encoder supports it, `gpu_memory` and `batch_size`
control how predictors are partitioned and sent to the GPU. It is
recommended to leave at least 1 GB of free GPU memory for model and
runtime overhead.

On systems with unified CPU/GPU memory (e.g., Apple M-series),
conservative settings for `gpu_memory` and `batch_size` may be required
to avoid memory contention.

## Author

Alexandre Assuncao, <alexcarssuncao@gmail.com>

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # Pre-train an encoder and encode a subset of samples
    enc <- sits_pre_train(
        samples = samples_modis_ndvi,
        rl_method = sits_ssl_mae(mask_ratio = 0.5)
    )

    point_ndvi <- sits_select(point_mt_6bands, bands = c("NDVI"))
    point_emb <- sits_encode(data = point_ndvi, encoder = enc)
    plot(point_emb)
}
```
