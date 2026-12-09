# Encode time series or data cubes

Encodes time series or raster data cubes using a pre-trained deep
learning encoder created by
[`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md).

The function dispatches on the class of `data` and supports two main
workflows:

- For time series input (objects of class `"sits"`), the method
  [`sits_encode.sits`](https://e-sensing.github.io/sits/reference/sits_encode.sits.md)
  is used. The output is a tibble with the original samples augmented by
  their encoded representations.

- For raster data cubes (objects of class `"raster_cube"`), the method
  [`sits_encode.raster_cube`](https://e-sensing.github.io/sits/reference/sits_encode.raster_cube.md)
  is used. The output is an embeddings cube, with the same tiling as the
  input cube and one band per embedding dimension.

## Usage

``` r
sits_encode(data, encoder, ...)

# S3 method for class 'tbl_df'
sits_encode(data, encoder, ...)

# S3 method for class 'derived_cube'
sits_encode(data, encoder, ...)

# Default S3 method
sits_encode(data, encoder, ...)
```

## Arguments

- data:

  Input data to be encoded. Either a set of time series (tibble of class
  `"sits"`) or a regular raster data cube (tibble of class
  `"raster_cube"`).

- encoder:

  Torch model trained by
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md).

- ...:

  Additional arguments passed to the corresponding `sits_encode` method,
  depending on the class of `data`.

## Value

A tibble of encoded time series (class `"sits"`) or an embeddings data
cube (class `"embeddings_cube"`), depending on the input type.

## Note

A typical sits encoding workflow includes:

1.  Selecting an ARD image collection with
    [`sits_cube`](https://e-sensing.github.io/sits/reference/sits_cube.md).

2.  Optionally copying data locally using
    [`sits_cube_copy`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md).

3.  Creating a regular data cube with
    [`sits_regularize`](https://e-sensing.github.io/sits/reference/sits_regularize.md).

4.  Optionally deriving additional indices with
    [`sits_apply`](https://e-sensing.github.io/sits/reference/sits_apply.md).

5.  Extracting time series with
    [`sits_get_data`](https://e-sensing.github.io/sits/reference/sits_get_data.md).

6.  Training an encoder using
    [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md).

7.  Encoding data with `sits_encode`.

Currently supported pre-trained encoders include:

- Self-supervised learning using LeJEPA architecture:
  [`sits_ssl_lejepa`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md).

- Supervised contrastive learning:
  [`sits_contrastive_learning`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md).

For detailed examples and usage, see the sits documentation at
<https://e-sensing.github.io/sitsbook/>.

## See also

Other self-supervised learning and embeddings:
[`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md),
[`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md),
[`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md),
[`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md),
[`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md),
[`sits_ssl_mae()`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md),
[`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)

## Author

Alexandre Assuncao, <alexcarssuncao@gmail.com>

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # train an encoder using self-supervised learning
    encoder <- sits_pre_train(
        samples_modis_ndvi,
        sits_ssl_lejepa(epochs = 20L)
    )
    # encode a set of time series into embeddings
    embeddings <- sits_encode(samples_modis_ndvi, encoder)
}
```
