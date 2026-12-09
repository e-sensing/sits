# Plot embeddings produced by a sits encoder

Plots a set of embeddings produced by
[`sits_encode`](https://e-sensing.github.io/sits/reference/sits_encode.md).
An embeddings tibble has the same structure as a `sits` tibble, but each
`time_series` entry holds a single observation whose columns are the
embedding dimensions instead of spectral bands.

Embedding dimensions are unordered and not individually interpretable,
so two kinds of views are offered through `mode`:

- `"PCA"` / `"tsne"` (projection views): each sample's embedding vector
  is projected to two dimensions and shown as a point colored by label,
  revealing whether the encoder separates the classes in the latent
  space. PCA is linear and deterministic; t-SNE is non-linear and
  emphasizes local cluster structure (requires the Rtsne package).

- `"dimensions"` (per-dimension view, the default): for each label, the
  embedding values are summarized as a box plot per dimension (box =
  interquartile range, line = median). The x axis is discrete, so the
  dimensions are not connected - their order is arbitrary and does not
  represent a continuous quantity.

## Usage

``` r
# S3 method for class 'embeddings'
plot(x, y, ..., mode = c("dimensions", "PCA", "tsne"), palette = "Set3")
```

## Arguments

- x:

  Object of class "embeddings".

- y:

  Ignored.

- ...:

  Further arguments forwarded to the projection function of the selected
  `mode`: [`stats::prcomp`](https://rdrr.io/r/stats/prcomp.html) (e.g.
  `scale.`) for `"PCA"`, or
  [`Rtsne::Rtsne`](https://rdrr.io/pkg/Rtsne/man/Rtsne.html) (e.g.
  `perplexity`, `max_iter`, `theta`) for `"tsne"`. Ignored for
  `"dimensions"`.

- mode:

  Plot mode: `"dimensions"` (default) for a per-dimension boxplot, or
  `"PCA"` / `"tsne"` for a 2D projection colored by label.

- palette:

  HCL palette (see
  [`grDevices::hcl.pals()`](https://rdrr.io/r/grDevices/palettes.html))
  used for labels not present in the sits color table.

## Value

For `"PCA"`/`"tsne"`, a ggplot2 plot object with one point per
embedding, colored by label. For `"dimensions"`, a list of ggplot2 plot
objects, one per label.

## Author

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # Pre-train an encoder and encode a set of samples
    enc <- sits_pre_train(
        samples = samples_modis_ndvi,
        rl_method = sits_ssl_mae(mask_ratio = 0.5)
    )
    samples_encoded <- sits_encode(
        data = samples_modis_ndvi,
        encoder = enc
    )
    # per-dimension boxplot (default)
    plot(samples_encoded)
    # 2D projection colored by label (PCA)
    plot(samples_encoded, mode = "PCA")
    # non-linear projection with t-SNE
    plot(samples_encoded, mode = "tsne")
}
```
