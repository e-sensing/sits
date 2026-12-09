# Plot t-SNE results for sits models

Plots a t-SNE projection from a sits_tsne object, coloring samples by
class labels.

## Usage

``` r
# S3 method for class 'sits_tsne'
plot(x, y, palette = NULL, ...)
```

## Arguments

- x:

  Object of class `"sits_tsne"` returned by `sits_tsne()`.

- y:

  Ignored (for S3 compatibility with
  [`plot()`](https://e-sensing.github.io/sits/reference/plot.md)
  generic).

- palette:

  Optional palette name understood by SITS' internal color utilities. If
  `NULL`, uses the package default.

- ...:

  Passed to
  [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html)
  (e.g., `size`, `alpha`).

## Value

(Invisibly) returns the ggplot object after drawing it.
