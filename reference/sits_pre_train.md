# Pre-train deep learning models for sits

Runs self-supervised and pre-training for Earth observation time series
using sits. The result of the function is an embedding model that can be
used to produce embeddings from Earth observation data cubes.

The function is a thin wrapper that validates inputs and dispatches to a
user-selected deep learning pre-training method. The method is
responsible for preparing training data, fitting the model, and
returning a `"sits_model"` encoder that can be used later by
[`sits_encode`](https://e-sensing.github.io/sits/reference/sits_encode.md).

Pre-training methods are created by factory functions available. The
package offers three self-supervised learning methods:

- [`sits_ssl_lejepa`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md)
  based on the LeJEPA method proposed by Balestriero and LeCun (2025);

- [`sits_ssl_vicreg`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)
  based on the VICReg method proposed by Bardes, Ponce, and LeCun
  (2022);

- [`sits_ssl_mae`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md)
  based on masked autoencoders adapted to image time series, similar to
  Tseng et al. (2024).

Two supervised learning methods are available:

- [`sits_contrastive_learning`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md)
  that adapts the supervised contrastive learning proposed by Khosla et
  al.(2020) to image time series.

- [`sits_barlow_twins`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md)
  that is a version for labelled time series of the approach proposed by
  Zbontar et al.(2021)

These factories return a function (closure) that implements the full
pre-training procedure when called with `samples`.

## Usage

``` r
sits_pre_train(samples, rl_method)
```

## Arguments

- samples:

  Time-series samples as a tibble of class `"sits"`. Labels are optional
  and may or may not be used depending on the selected pre-training
  method.

- rl_method:

  A pre-training representation learning method used to build an encoder
  that generates embeddings (e.g.,
  [`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md)
  or
  [`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md)).
  It must be a function that takes `samples` and returns a
  `"sits_encoder"` object.

## Value

A `"sits_encoder"` closure containing the pre-trained deep learning
encoder and the metadata required for subsequent encoding (e.g., band
order, feature naming, and normalization statistics, when applicable).

## References

Balestriero, R. & LeCun, Y. (2025). *LeJEPA: Provable and Scalable
Self-Supervised Learning Without the Heuristics*. arXiv:2511.08544.

Bardes, A., Ponce, J., & LeCun, Y. (2022). *VICReg:
Variance-Invariance-Covariance Regularization for Self-Supervised
Learning*. International Conference on Learning Representations (ICLR).

Khosla, P., Teterwak, P., Wang, C., et al. (2020). *Supervised
Contrastive Learning*. arXiv:2004.11362.

Zbontar, J., Jing, L., Misra, I., LeCun, Y., & Deny, S. (2021). *Barlow
Twins: Self-Supervised Learning via Redundancy Reduction*. Proceedings
of the 38th International Conference on Machine Learning (ICML).

Tseng, G., Cartuyvels, R., Zholkov, I. et al.(2024). *Lightweight,
Pre-trained Transformers for Remote Sensing Timeseries*.
arXiv:2304.14065.

## See also

Other self-supervised learning and embeddings:
[`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md),
[`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md),
[`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md),
[`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md),
[`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md),
[`sits_ssl_mae()`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md),
[`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md)

## Author

Alexandre Assuncao <alexcarssuncao@gmail.com>

Rolf Simoes <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    mae_model <- sits_pre_train(
        samples = samples_modis_ndvi,
        rl_method = sits_ssl_mae(
            encoder_model = sits_tempcnn(),
            mask_ratio = 0.5
        )
    )
}
```
