# Print accuracy summary

Adaptation of the caret::print.confusionMatrix method for the more
common usage in Earth Observation.

## Usage

``` r
sits_accuracy_summary(x, digits = NULL)
```

## Arguments

- x:

  Object of class `sits_accuracy`.

- digits:

  Number of significant digits when printed.

## Value

Called for side effects.

## See also

Other validation and accuracy:
[`sits_accuracy()`](https://e-sensing.github.io/sits/reference/sits_accuracy.md),
[`sits_kfold_validate()`](https://e-sensing.github.io/sits/reference/sits_kfold_validate.md),
[`sits_validate()`](https://e-sensing.github.io/sits/reference/sits_validate.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>
